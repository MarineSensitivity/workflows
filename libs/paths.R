# shared version and path configuration ----
# sourced by all workflow notebooks and apps

ver <- Sys.getenv("MS_VER", "v11") # version string; change on branches (e.g., "v3b"). MS_VER overrides it for a
                                  # version-agnostic run of ONE notebook (e.g. DEPLOY_STAC=1 MS_VER=v8); a pipeline
                                  # run never sets it (ver_prev below still names v11's predecessor)
ver_prev <- "v10" # previous version (bootstrap_version.qmd clones its unchanged ingests; the
                 # score gate compares against it)

# v8 spatial sampling unit: GLOBAL 0.05 degree raster cell in [-180,180]
# (rolled back from H3 hex; grid aligned to Bio-Oracle v3 + AquaX topology)

is_server <- Sys.info()[["sysname"]] == "Linux"
# laptop: sources live under ~/_big (fast local disk), NOT Google Drive — Drive streaming is
# unreliable and slow for the big rasters/shapefiles. Inputs are hydrated into ~/_big/msens/
# {derived,raw} (see dev notes); dir_derived == dir_big here. Server uses the /share mount.
dir_data <- ifelse(is_server, "/share/data", "~/_big/msens")
dir_derived <- glue::glue("{dir_data}/derived")
dir_raw <- glue::glue("{dir_data}/raw")
dir_private <- ifelse(is_server, "/share/private", "~/_big/msens/private")
dir_big <- ifelse(is_server, "/share/data/big", "~/_big/msens/derived")

# versioned directories
dir_v <- glue::glue("{dir_derived}/{ver}")
dir_big_v <- ifelse(is_server, dir_v, glue::glue("{dir_big}/{ver}"))

# databases
spp_db <- glue::glue("{dir_big}/spp.duckdb")
sdm_db <- glue::glue("{dir_big_v}/sdm.duckdb")

# the object store, named ONCE (R2 migration; R2 is the only store from 2026-12). the published "marine
# atlas" (partitioned Parquet, COGs, PMTiles) is READ over HTTPS from the storage host, a Cloudflare
# Worker over the R2 bucket, and WRITTEN through om-publish (libs/om_publish.R). nothing reads or
# writes the AWS bucket the store lived in before (`oceanmetrics.io-public`, retired):
# scripts/check_no_s3.R fails when executed code names it.
#   store_base  the HTTPS front door; MSENS_STORE_BASE moves it, and msens::atlas_bases()$store reads
#               the same variable, so the notebooks and the package cannot disagree
#   atlas_http  the atlas root on it: {atlas_http}/{ver}/tables/zone.parquet
#   s3_atlas    the atlas root as an s3:// URI of the R2 bucket (its S3-compatible API). in this repo
#               it is a KEY ROOT: om_prefix() strips it to `marine-atlas/...` for the publisher, and
#               msens::store_http() maps it to atlas_http. no reader opens it.
store_base  <- sub("/+$", "", Sys.getenv("MSENS_STORE_BASE", "https://storage.oceanmetrics.io"))
atlas_http  <- paste0(store_base, "/marine-atlas")
s3_atlas    <- "s3://oceanmetrics-io-public-enam/marine-atlas"
dir_atlas_v <- glue::glue("{s3_atlas}/{ver}")

# Bio-Oracle v3 global environmental raster (0.05 deg, 12 layers) — the source
# of cell env covariates and the ocean mask for the global cell grid
bio_oracle_tif <- glue::glue("{dir_raw}/bio-oracle.org/bio-oracle_v3.tif")

# global 0.05 deg cell-id COG in [-180,180] (built by build_cell_grid.qmd);
# any SDM raster on this topology (Bio-Oracle, AquaX, resampled AquaMaps) maps to
# cell_id by position. Shared across versions.
cellid_tif <- glue::glue("{dir_derived}/r_cellid_global.tif")

# NOAA SEFSC Gulf of Mexico cetacean + sea-turtle monthly density shapefiles (NCEI 0256800 v2.2; 19 shapefiles
# plus ../spp_gmx.xlsx) read by ingest_sdm-gm.qmd. Local under dir_raw (hydrated by scripts/pull_from_laptop.sh,
# `--drive`), not Google Drive; GM_SHP_DIR overrides.
gm_shp_dir <- Sys.getenv("GM_SHP_DIR", unset = glue::glue(
  "{dir_raw}/sdm/gm/0256800/2.2/data/0-data/NOAA_SEFSC_Cetacean_SeaTurtle_SDM_shapefiles"))

# NOAA SEFSC Gulf line-transect survey effort + marine-mammal sightings (vessel 2003-2024, aerial 2011-2018) and the
# 40 km2 density-model hexagons, Lance Garrison's 2026-11-12 delivery (.rds + shapefiles + ReadMe), read by
# ingest_sefsc_gm-surveys.qmd. Local under dir_raw (hydrated by scripts/pull_from_laptop.sh, `--drive`), not Google
# Drive; SEFSC_SRC overrides.
sefsc_src <- Sys.getenv("SEFSC_SRC", unset = glue::glue("{dir_raw}/sefsc.noaa.gov/2026-11-12"))

# SWFSC Becker et al. (2020b) California Current cetacean densities: one Esri file geodatabase, 13 layers
# (ingest_swfsc_cce.qmd). Local under dir_raw (hydrated by scripts/pull_from_laptop.sh), not Google Drive;
# CCE_GDB overrides it.
cce_gdb <- Sys.getenv("CCE_GDB", unset = glue::glue(
  "{dir_raw}/sdm/swfsc/Predictive Models of Cetacean Densities in the California Current Ecosystem, 2020b/",
  "swfsc_cce_becker_et_al_2020b.gdb"))

# OBIS + WoRMS export of marinebon/obisindicators (v11 Q1): one folder per monthly release
# (`obis-h3/vYYYYMMDD/`: obis_cell.parquet, worms_taxon.parquet, release.json beside the indicators).
# `~/_big` is the external disk on the Mac mini (a symlink to /Volumes/msens_big/_big), so one spelling
# serves the laptop and the mini. libs/obis_h3.R reads from here and falls back to obis_h3_url (HTTPS)
# when the folder is absent -- the published location after the monthly job (first run 2026-11-01).
obis_h3_dir     <- ifelse(is_server, "/share/data/obis/obis-h3", "~/_big/obis/obis-h3")
obis_h3_release <- Sys.getenv("OBIS_H3_RELEASE", "v20261012")   # the release every v11 record count comes from
obis_h3_url     <- paste0(store_base, "/obis-h3")                 # the storage host (R2), not the retired AWS bucket

# AquaMaps source db + precomputed bilinear weight table (HCAF 0.5 deg -> 0.05 deg
# cells; built once by ingest_aquamaps.qmd, shared across versions on this grid).
# The 3.7GB am.duckdb + weights live under dir_big (~/_big, fast local disk) on the
# laptop; prefer that copy when present, else the shared dir_derived location.
.am_dir <- { p <- glue::glue("{dir_big}/aquamaps")
             if (dir.exists(path.expand(p))) p else glue::glue("{dir_derived}/aquamaps") }
am_db  <- glue::glue("{.am_dir}/am.duckdb")
w05_db <- glue::glue("{.am_dir}/am_w05.duckdb")

# AquaX 2026-04 delivery (v9 `ax` dataset): per-species suitability TIFs ALREADY on the
# global05 grid, masked to ply_boem-usa.gpkg (US waters only). Laptop-only input — the
# server never needs the TIFs (COGs go to S3, Parquet stays with the pipeline).
ax_dir         <- glue::glue("{dir_data}/AquaX_2026-04")
ax_tif_dir     <- glue::glue("{ax_dir}/SDM/MBON_USA_BOEM_masked_emmean_matched_species_TIF_TIF")
ax_summary_csv <- glue::glue("{ax_dir}/SDM/MBON_USA_BOEM_masked_emmean_matched_species_TIF_species_summary.csv")
ax_xlsx        <- glue::glue("{ax_dir}/species_USA_2025-10-29_worms-only.xlsx")

# study-area (to-shore US EEZ) + Program-Area polygons for in_usa / in_pra membership
ply_usa_gpkg <- glue::glue("{dir_derived}/v1/ply_boem-usa.gpkg")            # shared
ply_pra_gpkg <- glue::glue("{dir_derived}/{ver_prev}/ply_programareas_2026_{ver_prev}.gpkg")

# zone table names
tbl_er <- glue::glue("ply_ecoregions_2025")
tbl_pra <- glue::glue("ply_programareas_2026_{ver}")
tbl_sr <- glue::glue("ply_subregions_2026_{ver}")

# pmtiles table names (unversioned — scores joined at render time)
tbl_er_pm <- "ply_ecoregions_2025"
tbl_pra_pm <- "ply_programareas_2026"

# version suffix for backward compatibility (e.g., "_v3")
v_sfx <- glue::glue("_{ver}")

# server type detection (MSENS_ENV=prod set in prod docker-compose.yml)
is_prod <- Sys.getenv("MSENS_ENV") == "prod"

# pmtiles (shared across versions — geometry only, scores joined at render time)
dir_pmtiles <- glue::glue("{dir_derived}/pmtiles")
pmtiles_base_url <- ifelse(
  is_prod,
  "/pmtiles", # prod: relative path on same host
  "https://file.marinesensitivity.org/pmtiles"
) # laptop + dev: file subdomain
