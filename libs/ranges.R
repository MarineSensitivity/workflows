# ranges.R: the steps the range ingests share (IUCN, BirdLife, FAO) ----
#
# sourced by ingest_iucnredlist.org_ranges.qmd, ingest_birdlife.org_botw.qmd and ingest_fao.org_ranges.qmd. The engine and
# its checks are msens functions with unit tests; here is only where things live, the gates, and the release tables.

# paths and settings of one source. RANGES_WORKERS sets the parallel processes (default: all cores but two, at most `max_workers`)
range_setup <- function(ds_key, version, max_workers = 8L) {
  dir <- fs::path_expand(glue::glue("{dir_derived}/ranges/{ds_key}"))
  cfg <- list(ds_key = ds_key, version = version, dir = dir, dir_store = fs::path(dir, "store"), dir_release = fs::path(dir, version),
              cellid_tif = fs::path_expand(cellid_tif), area_tif = fs::path_expand(glue::glue("{dir_derived}/r_area_km2_global.tif")),
              workers = as.integer(Sys.getenv("RANGES_WORKERS", min(max_workers, max(1L, parallel::detectCores() - 2L)))))
  fs::dir_create(c(cfg$dir_store, cfg$dir_release, here::here("data/ranges")))
  stopifnot("run build_cell_grid.qmd first" = file.exists(cfg$cellid_tif))
  if (!file.exists(cfg$area_tif)) {
    tmp <- paste0(cfg$area_tif, ".tmp.tif")
    terra::writeRaster(msens::grid_area_km2(terra::rast(cfg$cellid_tif)), tmp, datatype = "FLT8S", overwrite = TRUE, gdal = c("COMPRESS=DEFLATE", "TILED=YES"))
    file.rename(tmp, cfg$area_tif)
  }
  cfg
}

# stop unless every species that should be there is there and passes; a check may fail only with a reason written in
# data/ranges/check_exceptions.csv (ds_key, id, check, reason)
range_gates <- function(cfg, todo, built) {
  bad <- built[built$status == "failed", ]
  if (nrow(bad)) stop(nrow(bad), " species failed, e.g. ", paste(utils::head(paste0(bad$id, ": ", bad$message), 5), collapse = " | "))
  stopifnot("a species has no result" = setequal(built$id, todo$id))
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  f   <- msens::range_path(cfg$dir_store, todo$id, todo$key, "check")
  chk <- tibble::as_tibble(DBI::dbGetQuery(con, sprintf("SELECT * FROM read_parquet([%s], union_by_name = true)", paste0("'", f, "'", collapse = ", "))))
  n   <- chk |> dplyr::summarise(n = sum(n_feat), .by = id) |> dplyr::inner_join(dplyr::select(todo, id, n_feat), by = "id")
  stopifnot("a species has no check" = setequal(chk$id, todo$id), "features in the checks differ from the initial read" = all(n$n == n$n_feat))
  long <- chk |> dplyr::filter(!from_point) |> dplyr::select(id, presence, origin, seasonal, ok_area, ok_vertex, ok_repair) |>
    tidyr::pivot_longer(dplyr::starts_with("ok_"), names_to = "check", names_prefix = "ok_", values_to = "ok")
  ex   <- here::here("data/ranges/check_exceptions.csv")
  ex   <- if (file.exists(ex)) readr::read_csv(ex, show_col_types = FALSE) |> dplyr::filter(ds_key == cfg$ds_key) else tibble::tibble(id = integer(), check = character(), reason = character())
  long <- long |> dplyr::left_join(dplyr::distinct(ex, id, check, reason), by = c("id", "check"))
  sm   <- long |> dplyr::summarise(tested = dplyr::n(), passed = sum(ok), excepted = sum(!ok & !is.na(reason)), open = sum(!ok & is.na(reason)), .by = check)
  open <- long |> dplyr::filter(!ok, is.na(reason)) |> dplyr::left_join(dplyr::select(chk, id, presence, origin, seasonal, from_point, area_raw_km2, area_km2, area_pixel_km2, n_vertex, n_vertex_out) |>
    dplyr::filter(!from_point), by = c("id", "presence", "origin", "seasonal"))
  readr::write_csv(open, here::here(glue::glue("_output/logs/ranges_{cfg$ds_key}_open_checks.csv")))
  if (nrow(open)) { print(utils::head(as.data.frame(open), 20)); stop(nrow(open), " checks fail without a written reason (data/ranges/check_exceptions.csv)") }
  list(checks = chk, summary = sm)
}

# the same polygons through terra's touches rule, for a spread of species by size
range_second_engine <- function(cfg, todo, n = 40) {
  s   <- todo[todo$n_polygon > 0, ]; s <- s[order(s$n_bytes), ]
  s   <- s[unique(round(seq(1, nrow(s), length.out = min(n, nrow(s))))), ]
  one <- function(i) {
    op <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(op)))
    withr::local_envvar(OGR_STROKE_CURVE = "TRUE")
    x <- sf::st_read(s$gpkg[i], quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE fid BETWEEN %.0f AND %.0f AND "%s" = %.0f', s$layer[i], s$fid_min[i], s$fid_max[i], s$id_col[i], s$id[i]))
    x <- x[grepl("POLYGON|SURFACE", sf::st_geometry_type(x)) & msens::iucn_in_mask(x$presence, x$origin), ]
    if (!nrow(x)) return(NULL)
    t <- msens::cells_from_ranges(x, cfg$cellid_tif)$cell_id
    e <- arrow::read_parquet(msens::range_path(cfg$dir_store, s$id[i], s$key[i], "cell"), col_select = c("cell_id", "in_mask")); e <- unique(e$cell_id[e$in_mask])
    tibble::tibble(id = s$id[i], n_cells = length(e), only_here = length(setdiff(e, t)), only_terra = length(setdiff(t, e)))
  }
  r <- parallel::mclapply(seq_len(nrow(s)), one, mc.cores = cfg$workers, mc.preschedule = FALSE)
  stopifnot("a worker of the second engine failed" = !any(vapply(r, inherits, NA, "try-error")))
  dplyr::bind_rows(r)
}

# species.parquet (all taxa, built or not) and ranges.duckdb of one version. `since` is the first version whose release
# already held the same range, read from the releases beside this one
range_release <- function(cfg, sp, checks) {
  size <- checks |> dplyr::summarise(area_mask_km2 = sum(area_km2[in_mask], na.rm = TRUE), n_cells_mask = sum(n_cells[in_mask]), .by = id)
  past <- setdiff(fs::path_file(fs::dir_ls(cfg$dir, type = "directory")), c("store", cfg$version))
  past <- sort(past[file.exists(fs::path(cfg$dir, past, "species.parquet")) & past < cfg$version])
  seen <- dplyr::bind_rows(lapply(past, function(v) arrow::read_parquet(fs::path(cfg$dir, v, "species.parquet"), col_select = c("id", "key")) |> dplyr::mutate(since = v))) 
  sp   <- sp |> dplyr::left_join(size, by = "id") |> dplyr::mutate(version = cfg$version)
  sp   <- if (nrow(seen)) sp |> dplyr::left_join(dplyr::filter(seen, !is.na(key)) |> dplyr::arrange(since) |> dplyr::distinct(id, key, .keep_all = TRUE), by = c("id", "key")) else dplyr::mutate(sp, since = NA_character_)
  sp   <- sp |> dplyr::mutate(since = dplyr::if_else(eligible, dplyr::coalesce(since, cfg$version), NA_character_)) |> dplyr::arrange(id)
  msens::write_atlas_parquet(sp, fs::path(cfg$dir_release, "species.parquet"))
  n    <- msens::ranges_db(dplyr::filter(sp, eligible), cfg$dir_store, fs::path(cfg$dir_release, "ranges.duckdb"))
  con  <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  k    <- sp$eligible
  hash <- DBI::dbGetQuery(con, sprintf("SELECT substr(md5('%s'), 1, 16) AS h", paste(sp$id[k], sp$key[k], collapse = ",")))$h
  list(counts = n, since = dplyr::count(dplyr::filter(sp, eligible), since), hash = hash)
}

# merge input of a release: only when RANGES_DIST names the release libs/paths.R is set to
range_dist <- function(cfg, sp, manifest, test = FALSE) {
  want <- Sys.getenv("RANGES_DIST")
  if (!nzchar(want) || test) { logger::log_info("merge input not written (RANGES_DIST unset{if (test) ' or a test run' else ''})"); return(invisible(NULL)) }
  # the 2026 ranges enter with v12 (Ben, 2026-12-23): v1 to v11 stay as they were released
  if (as.integer(gsub("[^0-9]", "", want)) < 12L) stop("the new ranges are for v12 and later; ", want, " keeps the ranges it was built with")
  if (want != ver) stop("RANGES_DIST=", want, " but libs/paths.R is set to ", ver)
  dir_dist <- fs::path_expand(glue::glue("{dir_big_v}/marine-atlas/dist/dataset={cfg$ds_key}"))
  tmp      <- paste0(dir_dist, ".new"); if (fs::dir_exists(tmp)) fs::dir_delete(tmp)
  n <- msens::ranges_write_dist(dplyr::mutate(sp, val = er_score), cfg$dir_store, tmp, cfg$ds_key)
  if (fs::dir_exists(dir_dist)) fs::dir_delete(dir_dist)
  fs::file_move(tmp, dir_dist)
  readr::write_csv(sp, glue::glue("{dir_dist}/../model_{cfg$ds_key}.csv"))
  msens::write_manifest(manifest, target = paste0("ingest_", cfg$ds_key), content_hash = msens::hash_parquet(glue::glue("{dir_dist}/*.parquet")),
                        stats = list(ds_key = cfg$ds_key, ver = ver, source_version = cfg$version, n_species = nrow(sp), n_parquet = n))
  logger::log_info("{cfg$ds_key}: {n} species written to {dir_dist}")
}

# FAO's two codes in the IUCN vocabulary. DISPORDER 1 = the range at sea, 2 = in inland waters (measured, see the notebook);
# PRESENCE 1 = certain, 2 = not certain -> IUCN 1 Extant, 6 Presence Uncertain. Stops on a code it does not know
fao_range_codes <- function(disporder, presence) {
  stopifnot("an FAO DISPORDER code this function does not know" = all(disporder %in% 1:2), "an FAO presence code this function does not know" = all(presence %in% 1:2))
  tibble::tibble(at_sea = disporder == 1, presence = ifelse(presence == 1, 1L, 6L), origin = 1L, seasonal = 1L)
}
