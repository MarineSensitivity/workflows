# range evidence helpers for explore_range_evidence.qmd ----
# the regional evidence of where a species lives (WoRMS documented distributions on Marine Regions places,
# AquaMaps FAO areas, occurrence-occupied regions) brought onto one 0.5-degree analysis grid (the AquaMaps
# HCAF grid, 720 x 360, idx = row * 720 + col + 1 from the north-west corner) so each can be scored against
# an expert range. pure helpers only: the notebook owns the caches, the tables and the figures.

librarian::shelf(dplyr, glue, jsonlite, purrr, stringr, terra, tibble, quiet = TRUE)

RE_MR_REST <- "https://marineregions.org/rest"
RE_NC05    <- 720L
RE_NR05    <- 360L

#' global05 cell_id (7200 x 3600, row-major from the north-west) -> 0.5-degree idx (720 x 360)
re_idx05_sql <- function(cell_id = "cell_id") glue(
  "(((({cell_id} - 1) // 7200) // 10) * 720 + ((({cell_id} - 1) % 7200) // 10) + 1)")

#' the empty 0.5-degree raster the indices refer to
re_rast05 <- function() rast(
  nrows = RE_NR05, ncols = RE_NC05, xmin = -180, xmax = 180, ymin = -90, ymax = 90, crs = "EPSG:4326")

#' fetch one url into a cache file (skipped when present); returns TRUE when the file exists afterwards
re_fetch <- function(url, f, pause = 0.15, tries = 3) {
  if (file.exists(f) && file.size(f) > 0) return(TRUE)
  for (i in seq_len(tries)) {
    ok <- tryCatch({
      h <- curl::new_handle(timeout = 180, useragent = "range-evidence-notebook (R curl)")
      r <- curl::curl_fetch_memory(url, handle = h)
      if (r$status_code == 200) { writeBin(r$content, f); TRUE }
      else if (r$status_code == 404) { writeLines("{}", f); TRUE }   # no such record / no geometry: cached as empty
      else FALSE
    }, error = \(e) FALSE)
    Sys.sleep(pause)
    if (ok) return(TRUE)
    Sys.sleep(2 * i)
  }
  FALSE
}

#' Marine Regions gazetteer records (place type, bbox, accepted MRGID) for a vector of MRGIDs, cached one json each
re_mr_records <- function(mrgids, dir_cache, progress = TRUE) {
  dir.create(file.path(dir_cache, "rec"), recursive = TRUE, showWarnings = FALSE)
  mrgids <- sort(unique(as.integer(mrgids)))
  f  <- file.path(dir_cache, "rec", paste0(mrgids, ".json"))
  ok <- logical(length(f))
  for (i in seq_along(f)) {
    ok[i] <- re_fetch(glue("{RE_MR_REST}/getGazetteerRecordByMRGID.json/{mrgids[i]}/"), f[i])
    if (progress && i %% 250 == 0) message(glue("mr records {i} / {length(f)}"))
  }
  map2_dfr(mrgids[ok], f[ok], \(id, p) {
    x <- tryCatch(fromJSON(p), error = \(e) list())
    if (!length(x) || is.null(x$MRGID)) return(tibble(mrgid = id, place_type = NA_character_))
    nz <- \(v) if (is.null(v)) NA else v
    tibble(mrgid = id, place_type = nz(x$placeType), name = nz(x$preferredGazetteerName), source = nz(x$gazetteerSource),
           status = nz(x$status), accepted = as.integer(nz(x$accepted)),
           lat = as.numeric(nz(x$latitude)), lon = as.numeric(nz(x$longitude)),
           ymin = as.numeric(nz(x$minLatitude)), ymax = as.numeric(nz(x$maxLatitude)),
           xmin = as.numeric(nz(x$minLongitude)), xmax = as.numeric(nz(x$maxLongitude)))
  })
}

#' fetch the geometries of a vector of MRGIDs (json-ld with WKT), cached one json each; returns the cache paths
re_mr_geoms_fetch <- function(mrgids, dir_cache, progress = TRUE) {
  dir.create(file.path(dir_cache, "geom"), recursive = TRUE, showWarnings = FALSE)
  mrgids <- sort(unique(as.integer(mrgids)))
  f  <- file.path(dir_cache, "geom", paste0(mrgids, ".json"))
  ok <- logical(length(f))
  for (i in seq_along(f)) {
    ok[i] <- re_fetch(glue("{RE_MR_REST}/getGazetteerGeometries.jsonld/{mrgids[i]}/"), f[i])
    if (progress && i %% 100 == 0) message(glue("mr geoms {i} / {length(f)}"))
  }
  tibble(mrgid = mrgids, f = f, fetched = ok)
}

#' WKT strings of one cached Marine Regions geometry file (character(0) when the place has no geometry)
re_mr_wkt <- function(f) {
  x <- tryCatch(fromJSON(f, simplifyVector = FALSE), error = \(e) list())
  g <- x[["mr:hasGeometry"]]
  if (is.null(g)) return(character(0))
  if (!is.null(g[["gsp:asWKT"]])) g <- list(g)
  w <- map_chr(g, \(z) { v <- z[["gsp:asWKT"]]; if (is.list(v)) v[["@value"]] %||% NA_character_ else v %||% NA_character_ })
  str_trim(str_remove(w[!is.na(w)], "^<[^>]+>\\s*"))
}

#' 0.5-degree cells (idx) touched by a set of WKT geometries: planar, every touched cell kept so a small place
#' (an estuary, a bay) keeps at least one cell. points and lines count as the cell(s) they fall in; a geometry
#' collection contributes its polygons when it has any.
re_wkt_idx05 <- function(wkt, r05 = re_rast05()) {
  if (!length(wkt)) return(integer(0))
  idx <- map(wkt, \(w) {
    g <- tryCatch(suppressWarnings(sf::st_as_sfc(w, crs = 4326)), error = \(e) NULL)
    if (is.null(g) || all(sf::st_is_empty(g))) return(integer(0))
    if (any(sf::st_geometry_type(g) == "GEOMETRYCOLLECTION")) {
      gp <- tryCatch(suppressWarnings(sf::st_collection_extract(g, "POLYGON")), error = \(e) NULL)
      if (!is.null(gp) && length(gp) && !all(sf::st_is_empty(gp))) g <- gp
      else g <- suppressWarnings(sf::st_cast(sf::st_collection_extract(g, "LINESTRING"), "MULTIPOINT"))
    }
    v <- tryCatch(vect(g), error = \(e) NULL)
    if (is.null(v)) return(integer(0))
    # a geometry written 0..360 or running past +180 is brought back by wrapping the cell columns
    if (ext(v)$xmax > 180) {
      r2  <- rast(nrows = RE_NR05, ncols = RE_NC05 * 2L, xmin = -180, xmax = 540, ymin = -90, ymax = 90, crs = "EPSG:4326")
      cl  <- tryCatch(cells(r2, v, touches = TRUE)[, "cell"], error = \(e) integer(0))
      row <- (cl - 1L) %/% (RE_NC05 * 2L); col <- ((cl - 1L) %% (RE_NC05 * 2L)) %% RE_NC05
      return(as.integer(row * RE_NC05 + col + 1L))
    }
    as.integer(tryCatch(cells(r05, v, touches = TRUE)[, "cell"], error = \(e) integer(0)))
  })
  sort(unique(unlist(idx)))
}

#' the 0.5-degree cell (idx) holding a lon/lat point (NA when either is missing)
re_pt_idx05 <- function(lon, lat) {
  r <- pmin(RE_NR05 - 1L, pmax(0L, as.integer(floor((90 - lat) / 0.5))))
  c <- as.integer(floor((((lon + 180) %% 360)) / 0.5)) %% RE_NC05
  ifelse(is.na(lon) | is.na(lat), NA_integer_, r * RE_NC05 + c + 1L)
}

#' confusion of an evidence footprint against a truth footprint, both as integer vectors of cell idx
re_confusion <- function(ev, truth) {
  tp <- length(intersect(ev, truth))
  tibble(n_ev = length(ev), n_truth = length(truth), tp = tp,
         recall    = if (length(truth)) tp / length(truth) else NA_real_,   # share of the range the evidence admits
         precision = if (length(ev))    tp / length(ev)    else NA_real_,   # share of the admitted area that is range
         jaccard   = if (length(union(ev, truth))) tp / length(union(ev, truth)) else NA_real_)
}

#' one published OBIS (MPA Europe) model on the 0.5-degree grid, read over http from the COG's overviews
#' (gdalwarp -ovr AUTO -r max, so a cell carries the highest overview pixel it holds): the present-day prediction
#' (band 1) into pred/{aphia}.tif, the pipeline's seven masks into mask/{aphia}.tif and thresholds into thr/.
#' skipped when cached; returns TRUE when all three files exist.
re_obis05_fetch <- function(aphia, url_pred, url_mask, url_thr, dir_cache) {
  dir_cache <- path.expand(dir_cache)   # gdalwarp is handed a quoted path: a leading ~ would not be expanded
  f <- file.path(dir_cache, c("pred", "mask", "thr"), paste0(aphia, c(".tif", ".tif", ".parquet")))
  for (d in unique(dirname(f))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  warp <- \(url, out) if (!file.exists(out)) {
    tmp <- paste0(out, ".tmp.tif")
    system2("gdalwarp", c("-q", "-overwrite", "-ovr", "AUTO", "-r", "max", "-te", "-180", "-90", "180", "90", "-ts", "720", "360",
                          shQuote(paste0("/vsicurl/", url)), shQuote(tmp)), stdout = FALSE, stderr = FALSE)
    if (file.exists(tmp) && file.size(tmp) > 0) file.rename(tmp, out)
  }
  warp(url_pred, f[1]); warp(url_mask, f[2])
  if (!file.exists(f[3])) tryCatch(curl::curl_download(url_thr, f[3], quiet = TRUE), error = \(e) NULL)
  all(file.exists(f))
}
