# publish_gm_cogs.R — paint each ANNUAL gm|{sp_id} surface to a COG on the global 0.05° grid and
# publish it to the store for titiler /cog. Supports the AquaMaps-vs-GoMex swipe compare page. A focused
# demo publish (the reproducible home is publish_native.qmd once gm is folded into the pipeline).
#
#   Rscript scripts/publish_gm_cogs.R                      # DRY RUN (the default): paints, writes the registry, and
#                                                          # runs the publisher's dry run -- nothing is uploaded
#   GM_COG_PUBLISH=1 Rscript scripts/publish_gm_cogs.R     # uploads through om-publish (OM_STORE=r2: R2 only)
#
# Until 2026-12 this uploaded unless GM_COG_S3 was emptied, and wrote AWS URLs into the registry. The registry's
# asset_url now names the storage host (gm_cog_url()), where the objects are read.
suppressMessages({library(dplyr); library(readr); library(fs); library(glue); library(arrow)
                  library(terra); library(logger); library(purrr); library(msens)})
source(here::here("libs/paths.R"))

ds_key   <- "gm"
dir_dist <- glue("{dir_big_v}/marine-atlas/dist/dataset={ds_key}")
mdl_csv  <- glue("{dir_big_v}/marine-atlas/dist/model_{ds_key}.csv")
dir_cog  <- glue("{dir_big_v}/marine-atlas/native/{ds_key}"); dir_create(dir_cog)
s3_dst   <- glue("{s3_atlas}/{ver}/native/{ds_key}")            # the KEY ROOT of the COGs: marine-atlas/v8/native/gm
# the URL a published COG is read at: the storage host (libs/paths.R atlas_http), never the retired AWS origin
gm_cog_url <- function(file, base = atlas_http, v = ver, ds = ds_key) glue("{base}/{v}/native/{ds}/{file}")
do_pub   <- nzchar(Sys.getenv("GM_COG_PUBLISH"))
stopifnot(dir_exists(dir_dist), file_exists(mdl_csv), file_exists(cellid_tif))

grid    <- grid_spec(rast(cellid_tif))
annual  <- read_csv(mdl_csv, show_col_types = FALSE) |> filter(interval == "annual")
log_info("gm annual surfaces to publish: {nrow(annual)}")

reg <- purrr::pmap_dfr(annual, function(mdl_key, sp_id, scientific_name, ...) {
  safe <- gsub("[^A-Za-z0-9._-]", "_", sp_id)
  pq   <- glue("{dir_dist}/{ds_key}_{safe}.parquet")
  if (!file_exists(pq)) { log_warn("missing {pq}"); return(NULL) }
  d <- read_parquet(pq)
  f <- glue("{dir_cog}/{ds_key}_{safe}.tif")
  msens::publish_cog(d$cell_id, d$val, f, grid, datatype = "INT1U", nodata = 0)
  tibble(mdl_key = mdl_key, sp_id = sp_id, scientific_name = scientific_name,
         cog = path_file(f), asset_url = as.character(gm_cog_url(path_file(f))))
})
write_csv(reg, glue("{dir_cog}/../gm_cog_registry.csv"))
log_info("wrote {nrow(reg)} gm COGs -> {dir_cog}")

# publish to the store (native/gm): a dry run unless GM_COG_PUBLISH=1
stopifnot("every registry URL names the storage host" = all(startsWith(reg$asset_url, paste0(store_base, "/"))))
source(here::here("libs/om_publish.R"))                                 # the one writer: om-publish (om_store(): R2, or R2 then S3)
om_publish(dir_cog, s3_dst, really = do_pub, include = "*.tif", what = "gm COGs")
if (do_pub) log_info("published {dir_cog} -> {om_prefix(s3_dst)} ({om_store_label()})") else
  log_info("DRY RUN: nothing uploaded (GM_COG_PUBLISH=1 publishes {dir_cog} -> {om_prefix(s3_dst)})")
cat(glue("DONE: {nrow(reg)} gm annual COGs {if (do_pub) 'published' else 'painted (dry run, not published)'}\n"))
