# data for manuscript_mst.qmd and manuscript_mst_supplement.qmd ----
#
# every v11 number in the manuscript comes from here, from four sources:
#   1. MST v11's PUBLISHED tables (storage host, anonymous HTTPS; listed by the release manifest), cached locally
#      under ~/_big/msens/derived/v11/marine-atlas/tables_published/ and queried with DuckDB;
#   2. the v11 score COGs named by the manifest (read over /vsicurl/ for the cell maps);
#   3. the build's committed evidence in data/v11/ (attribution run snapshots, occurrence-rule pairs);
#   4. the zone geometries under ~/_big/msens/derived/ (Program Areas, ecoregions, subregions, planning areas).
# numbers about EARLIER releases are typed in `history` below, each row citing its release notes or report.
# planning-area scores are DERIVED here (v11 does not publish that zone set): the area-weighted mean of the
# published cell scores over a zone_cell built with msens::zone_cells(), the same estimator that reproduces the
# published Program-Area scores to ~1e-13 (checked below, stopifnot).

librarian::shelf(
  arrow, DBI, dplyr, duckdb, flextable, fs, ggplot2, ggrepel, glue, here, jsonlite, officer, patchwork, png, purrr,
  readr, rnaturalearth, rphylopic, scales, sf, stringr, terra, tibble, tidyr,
  quiet = T)
options(readr.show_col_types = F, dplyr.summarise.inform = F)
sf_use_s2(F)

VER     <- "v11"
STORE   <- "https://storage.oceanmetrics.io/marine-atlas"
DER     <- path.expand("~/_big/msens/derived")
CACHE   <- glue("{DER}/{VER}/marine-atlas/tables_published")
DIR_MS  <- glue("{DER}/{VER}/manuscript_mst")                 # derived, cached products (zone_cell, rasters)
DIR_IMG <- here("images/manuscript_mst")
KAPPA   <- 0.05
N_TESTS <- 3932  # passing msens unit tests, devtools::test() on msens 0.68 (notes msens_2026-11 › 2026-11-12 first paper)
dir_create(c(CACHE, DIR_MS, glue("{DIR_IMG}/icons")))

# formatting ----
fmt <- function(x, d = 0) format(round(x, d), big.mark = ",", nsmall = d, trim = T, scientific = F)
f1  <- function(x) formatC(x, format = "f", digits = 1)
f2  <- function(x) formatC(x, format = "f", digits = 2)
pct <- function(x, d = 0) paste0(fmt(100 * x, d), "%")
and_list <- function(x) if (length(x) <= 1) x else paste(paste(head(x, -1), collapse = ", "), "and", tail(x, 1))

# published tables ----
man  <- fromJSON(glue("{STORE}/{VER}/manifest.json"))
TBLS <- c("zone", "metric", "zone_metric", "zone_cell", "cell", "cell_metric", "taxon", "taxon_denom",
          "zone_taxon", "dataset", "model", "taxon_model", "native_asset", "release_method", "listing")
stopifnot(all(TBLS %in% names(man$tables)))
options(timeout = 1800)
for (t in TBLS) {
  f <- glue("{CACHE}/{t}.parquet")
  if (!file_exists(f)) download.file(man$tables[[t]], f, mode = "wb", quiet = T)
}
con <- dbConnect(duckdb())
for (t in TBLS) dbExecute(con, glue("CREATE OR REPLACE VIEW {t} AS SELECT * FROM read_parquet('{CACHE}/{t}.parquet')"))
q <- function(sql) as_tibble(dbGetQuery(con, sql))

# components ----
comps <- read_csv(here("data/components.csv")) |> filter(key != "other") |> arrange(order)
COMP_SP <- comps$key[comps$kind == "species"]                               # the 7 scored species components
comp_lab <- setNames(comps$label, comps$key)
comp_col <- setNames(comps$colour, comps$key)
comp_col["primprod"] <- "#2f8f6f"                                           # productivity apart from Flora

# icons (PhyloPic, all CC0 1.0), fetched once into images/manuscript_mst/icons/ ----
icons <- tribble(
  ~key,               ~taxon,        ~uuid,                                  ~contributor,
  "bird",             "Puffinus",    "a8ecc1e9-f339-4d85-84c3-aa2fff47b2c1", "Juan Carlos Jerí",
  "mammal",           "Megaptera",   "012afb33-55c3-4fc6-9ae3-3a91fda32fd5", "Guillaume Dera",
  "turtle",           "Dermochelys", "1c65c811-4caa-4be3-9936-7a16e6905131", "Spotila & Chatterji",
  "fish",             "Thunnus",     "576e4c83-ba51-446a-9d6f-3c03ed4986e0", "Felix Vaux",
  "coral",            "Acropora",    "f6a243aa-5cb1-41a2-a52c-c8d4c4300104", "Guillaume Dera",
  "invertebrate",     "Octopus",     "85a4f59d-7a2e-4399-98e2-38d0edc75996", "Margot Michaud",
  "primary_producer", "kelp",        "15e4ab85-20d5-4dde-9491-454bce4aa8b6", "PhyloPic contributor (CC0)",
  "primprod",         "diatom",      "1ac6db29-fe9e-49d2-87de-4dbbd1767af5", "Levi Simons") |>
  mutate(png = glue("{DIR_IMG}/icons/{key}.png"))
for (i in seq_len(nrow(icons))) if (!file_exists(icons$png[i]))
  writePNG(get_phylopic(uuid = icons$uuid[i], format = "raster", height = 256), icons$png[i])
icon_png <- setNames(as.character(icons$png), icons$key)

# zones and their metrics ----
zm <- q("SELECT z.fld, z.val zone_key, m.metric_key, zm.val
         FROM zone_metric zm JOIN zone z USING (zone_seq) JOIN metric m USING (metric_seq)")
zval <- function(fld, key) zm |> filter(fld == !!fld, metric_key == !!key) |> select(zone_key, val)

ply_pa  <- read_sf(glue("{DER}/v2/ply_programareas_2026.gpkg")) |> select(region_key, programarea_key, programarea_name)
ply_eco <- read_sf(glue("{DER}/v1/ply_ecoregions_2025.gpkg"))
ply_eco <- ply_eco |> select(any_of(c("region_key", "ecoregion_key", "ecoregion_name")))
ply_sr  <- read_sf(glue("{DER}/ply_subregions_usa_2025-06.gpkg")) |> select(subregion_key)
ply_pl  <- read_sf(glue("{DER}/v1/ply_planareas_2025.gpkg"))
ply_pl  <- ply_pl |> select(any_of(c("region_key", "planarea_key", "planarea_name")))
ply_pa$programarea_name <- sub("^GOA Program Area ", "Gulf of America ", ply_pa$programarea_name)  # GOA is also the Gulf of Alaska's key
pa_name  <- setNames(ply_pa$programarea_name, ply_pa$programarea_key)
eco_name <- if ("ecoregion_name" %in% names(ply_eco)) setNames(ply_eco$ecoregion_name, ply_eco$ecoregion_key) else
  setNames(ply_eco$ecoregion_key, ply_eco$ecoregion_key)
n_pa  <- n_distinct(zm$zone_key[zm$fld == "programarea_key"])
n_eco <- n_distinct(zm$zone_key[zm$fld == "ecoregion_key"])
stopifnot(n_pa == 20, n_eco == 12, all(unique(zm$zone_key[zm$fld == "programarea_key"]) %in% ply_pa$programarea_key))

K_NAT  <- "score_v10_equalweights_global"
K_USA  <- "score_v10_equalweights_usa"
K_POOL <- "score_v10_equalweights_pooled"
K_ECO  <- "score_extriskspcat_primprod_ecoregionrescaled_equalweights"
comp_key <- function(comp, stat = "v10", denom = "global")
  if (comp == "primprod") glue("primprod_{stat}") else
    if (stat %in% c("v10", "share", "pct_nation", "mean_share")) glue("extrisk_{comp}_{stat}_{denom}") else glue("extrisk_{comp}_{stat}")

# Program-Area table: components (national, global), composites, ranks ----
pa_wide <- function(fld = "programarea_key") {
  base <- zm |> filter(fld == !!fld) |> distinct(zone_key)
  for (k in c(COMP_SP, "primprod")) base <- base |>
    left_join(zval(fld, comp_key(k)) |> rename(!!k := val), by = "zone_key")
  base |>
    left_join(zval(fld, K_NAT)  |> rename(composite = val), by = "zone_key") |>
    left_join(zval(fld, K_USA)  |> rename(composite_usa = val), by = "zone_key") |>
    left_join(zval(fld, K_POOL) |> rename(composite_pooled = val), by = "zone_key") |>
    left_join(zval(fld, K_ECO)  |> rename(composite_eco = val), by = "zone_key") |>
    mutate(rank_nat = rank(-composite), rank_usa = rank(-composite_usa), rank_eco = rank(-composite_eco))
}
pa <- pa_wide() |> left_join(st_drop_geometry(ply_pa), by = c("zone_key" = "programarea_key")) |>
  left_join(zval("programarea_key", comp_key("turtle", "ecoregion_rescaled")) |> rename(turtle_eco = val), by = "zone_key") |>
  mutate(name = programarea_name) |> arrange(desc(composite))
eco <- pa_wide("ecoregion_key") |> mutate(name = eco_name[zone_key]) |> arrange(desc(composite))

spear <- function(a, b) cor(a, b, method = "spearman", use = "complete.obs")
rho_eco_nat   <- spear(pa$composite, pa$composite_eco)
rho_glob_usa  <- spear(pa$composite, pa$composite_usa)
rho_glob_pool <- spear(pa$composite, pa$composite_pooled)
n_pa_above    <- sum(pa$composite > 100)

# per component, within-ecoregion vs national rank correlation and global vs usa (Program Areas)
comp_rho <- map_dfr(c(COMP_SP, "primprod"), \(k) {
  nat <- zval("programarea_key", comp_key(k)); eco_k <- zval("programarea_key", if (k == "primprod") "primprod_ecoregion_rescaled" else comp_key(k, "ecoregion_rescaled"))
  usa <- if (k == "primprod") nat else zval("programarea_key", comp_key(k, denom = "usa"))
  d <- nat |> rename(nat = val) |> inner_join(eco_k |> rename(eco = val), by = "zone_key") |> left_join(usa |> rename(usa = val), by = "zone_key")
  tibble(comp = k, n = nrow(d), rho_eco = spear(d$nat, d$eco), rho_usa = spear(d$nat, d$usa))
})

# study area, taxa and datasets ----
cell_us <- q("SELECT count(*) n, sum(area_km2) a FROM cell WHERE in_usa")
n_cells_usa  <- cell_us$n
area_usa_km2 <- cell_us$a

ds <- q("SELECT ds_key, name_short, response_type, is_scored, citation, link_info FROM dataset")
ds_scored <- ds |> filter(is_scored, ds_key != "ms_merge")
n_datasets_scored <- nrow(ds_scored)

# scored taxa: those with US cells in the national zone_taxon rows
tx_us <- q("
  SELECT zt.mdl_key, zt.sp_cat, zt.taxon_id, zt.taxon_authority, zt.sp_scientific, zt.sp_common, zt.er_code, zt.er_score,
         zt.share_global, zt.area_km2
  FROM zone_taxon zt WHERE zt.zone_fld = 'subregion_key' AND zt.zone_value = 'USA'")
n_taxa_scored <- n_distinct(tx_us$mdl_key)
taxa_by_comp  <- tx_us |> count(sp_cat, name = "n_taxa")

tx <- q("
  SELECT t.ms_merge_key, t.sp_cat, t.scientific_name, t.common_name, t.extrisk_code, t.er_score, t.er_mode,
         t.is_mmpa, t.is_mbta, d.total_usa, d.total_global, d.source denom_source
  FROM taxon t LEFT JOIN taxon_denom d USING (ms_merge_key)") |>
  mutate(mdl_key = glue("ms_merge|{ms_merge_key}") |> as.character(), f_us = total_usa / total_global)
if (!all(tx_us$mdl_key %in% tx$mdl_key)) tx <- tx |> mutate(mdl_key = ms_merge_key)
stopifnot(mean(tx_us$mdl_key %in% tx$mdl_key) > 0.99)
tx_sc <- tx |> semi_join(tx_us, by = "mdl_key")
n_dps <- sum(tx_sc$er_mode %in% "cell")
n_fringe <- sum(tx_sc$f_us < 0.01, na.rm = T)
share_fish_inv <- sum(tx_us$sp_cat %in% c("fish", "invertebrate")) / n_taxa_scored

# inputs per scored taxon, by response type
tm <- q("SELECT tm.ms_merge_key, tm.ds_key, d.response_type FROM taxon_model tm JOIN dataset d USING (ds_key) WHERE d.is_scored AND tm.ds_key <> 'ms_merge'") |>
  mutate(mdl_key = glue("ms_merge|{ms_merge_key}") |> as.character())
if (!any(tm$mdl_key %in% tx_us$mdl_key)) tm <- tm |> mutate(mdl_key = ms_merge_key)
inputs <- tm |> semi_join(tx_us, by = "mdl_key") |>
  group_by(mdl_key) |>
  summarise(has_suit = any(response_type == "suitability"), has_range = any(response_type == "range"),
            has_dens = any(response_type == "density"), suit_only = all(response_type == "suitability"))
n_dens_spp <- sum(inputs$has_dens)
share_suit_only <- sum(inputs$suit_only & !inputs$has_range) / n_taxa_scored  # AquaMaps alone (no range, no density)

# datasets table (taxa per dataset among the scored)
ds_taxa <- tm |> semi_join(tx_us, by = "mdl_key") |> count(ds_key, name = "n_taxa")

# the occurrence rule (committed evidence, data/v11/zone_weights_occ.csv) ----
occ_pairs <- read_csv(here("data/v11/zone_weights_occ.csv"))
occ_pairs <- occ_pairs |> mutate(gated = w == 0 | w_reason %in% c("dropped", "gated"))
occ <- list(
  g_pairs = sum(occ_pairs$gated),  g_spp = n_distinct(occ_pairs$mdl_key[occ_pairs$gated]),
  w_pairs = sum(!occ_pairs$gated & occ_pairs$w < 1), w_spp = n_distinct(occ_pairs$mdl_key[!occ_pairs$gated & occ_pairs$w < 1]))

# attribution (committed run snapshots, data/v11/attribution/; snapshot_scores.qmd) ----
att <- dir_ls(here("data/v11/attribution"), glob = "*.parquet") |> map_dfr(read_parquet) |>
  filter(zone_fld == "programarea_key")
FLAGS <- c(vgpm_integrated = "Productivity integrated over the year", turtle_suit = "Own sea-turtle models",
           turtle_rule = "Population-segment rule for turtles", occ_rule = "Occurrence gate",
           region_weight = "Encounter weight", fold_density = "Survey densities folded in",
           nc_atl_source = "2023 Atlantic seabird models", components_v11 = "Component labels")
avec <- function(v, key) att |> filter(variant == v, metric_key == key) |> select(zone_key = zone_value, val)
dstat <- function(a, b) { d <- inner_join(a, b, by = "zone_key", suffix = c("_a", "_b")) |> mutate(d = val_a - val_b); d }
one_flag <- c(no_vgpm = "vgpm_integrated", no_turtle_suit = "turtle_suit", no_turtle_rule = "turtle_rule",
              no_occ_rule = "occ_rule", no_region_weight = "region_weight", no_fold_density = "fold_density",
              nc_atl_2018 = "nc_atl_source", no_components = "components_v11")
attr_long <- imap_dfr(one_flag, \(flag, v) bind_rows(
  dstat(avec("full2023", K_NAT), avec(v, K_NAT)) |> mutate(score = "national"),
  dstat(avec("full2023", K_ECO), avec(v, K_ECO)) |> mutate(score = "within")) |>
  mutate(variant = v, flag = flag, rule = FLAGS[flag]))
attr_sum <- attr_long |> group_by(rule, flag, score) |>
  summarise(mean_abs = mean(abs(d)), max_abs = max(abs(d)), at = zone_key[which.max(abs(d))]) |> ungroup()
attr_nat <- attr_sum |> filter(score == "national", mean_abs > 0) |> arrange(desc(mean_abs))
attr_eco_max_mean <- max(attr_sum$mean_abs[attr_sum$score == "within"])
whole <- dstat(avec("v11", K_NAT), avec("control", K_NAT))
v10_v11 <- list(mean = mean(abs(whole$d)), max = max(abs(whole$d)), at = whole$zone_key[which.max(abs(whole$d))],
                rho = spear(whole$val_a, whole$val_b))
# the published v11 Program-Area composite must be the v11 run's
chk_v11 <- inner_join(avec("v11", K_NAT), zval("programarea_key", K_NAT), by = "zone_key")
stopifnot(max(abs(chk_v11$val.x - chk_v11$val.y)) < 1e-6)

# history (typed; each row cites its source) ----
history <- tribble(
  ~id,        ~date,        ~kind,    ~label,                                              ~fixed,                                         ~source,
  "BLM 1980", "1980-03-01", "agency", "Qualitative sensitivity matrix and narrative",      "Resources judged too disparate to rank",       "BLM 1980",
  "MMS 2007", "2007-04-01", "agency", "Shoreline Environmental Sensitivity Index",          "First numeric score per planning area",        "MMS 2007",
  "BOEM 2012","2012-07-01", "agency", "Satellite net primary productivity (VGPM)",          "Productivity half modernized",                 "Balcom et al. 2011; BOEM 2012",
  "RESA",     "2014-08-01", "agency", "About 17 expert-scored species per ecoregion",      "A formal model, equal weights",                "Niedoroda et al. 2014; BOEM 2016",
  "v1",       "2025-09-01", "major",  "17,333 species, 0.05° grid, ecoregion rescaling",   "Surrogates replaced; used in the 2025 proposal", "Best & White 2025; BOEM 2025",
  "v2",       "2026-01-01", "minor",  "Expert ranges mask suitability",                    "Walrus in the Atlantic (AquaMaps)",            "release notes",
  "v3",       "2026-02-01", "minor",  "US listing over the Red List; MMPA, MBTA floors",   "Federal status overridden by IUCN",            "release notes",
  "v4",       "2026-03-01", "minor",  "Turtle management units; risk by segment",          "Turtles north of the Aleutians",               "release notes",
  "v4b",      "2026-03-19", "minor",  "Turtle risk multiplied into suitability",           "Status 100 swamping poor habitat",             "release notes",
  "v5",       "2026-03-24", "minor",  "Mammal floor for FWS-managed species",              "No floor for walrus, manatee, sea otter",      "release notes",
  "v6",       "2026-04-09", "minor",  "Species ranged wholly outside the EEZ excluded",    "Guiana dolphin, harbor seal in the Gulf",      "release notes",
  "v7",       "2026-06-12", "major",  "Public default; validity decoupled from areas",     "Hidden gate: 9,424 to 16,153 valid species",   "release notes",
  "v8",       "2026-07-28", "minor",  "Whole-range inputs on a global grid",               "No range outside US waters to divide by",      "release notes",
  "v9",       "2026-08-27", "branch", "AquaX; population-segment rule (branch)",           "Humpback painted a flat 100",                  "release notes",
  "v7b",      "2026-09-20", "patch",  "Turtle threshold P ≥ 0.5; coverage floor (patch)",  "Alaska turtles above the Gulf",                "release notes",
  "v7c",      "2026-10-14", "patch",  "Record rule: turtles, right whale (patch)",         "Species never recorded in a region",           "release notes",
  "v10",      "2026-10-29", "minor",  "Share of each species' range, national average",    "Rescaling cannot rank across regions",         "release notes",
  "v11",      "2026-11-07", "major",  "General, flagged, tested rules; effects measured",  "Hand-built rules; risk counted twice",         "release notes") |>
  mutate(date = as.Date(date))

# text helpers for the Results ----
top_pa <- head(pa, 5)
national_text <- and_list(glue("{top_pa$name} ({fmt(top_pa$composite)})"))
comp_top <- map_chr(c(COMP_SP, "primprod"), \(k) {
  v <- pa[[k]]; i <- which.max(v); glue("{tolower(comp_lab[k])} peak in {pa$name[i]} ({fmt(v[i])})") })
components_text <- and_list(comp_top)
nn <- pa |> mutate(d = rank_eco - rank_nat)
tt_eco <- pa |> arrange(desc(turtle_eco)) |> head(3)
movers_up <- nn |> filter(d >= 5) |> arrange(desc(d)); movers_dn <- nn |> filter(d <= -5) |> arrange(d)
normalization_text <- glue(
  "{nrow(movers_up)} areas rise five or more places when ranked across the nation ",
  "({and_list(glue('{movers_up$name}, {movers_up$rank_eco} to {movers_up$rank_nat}'))}) and {nrow(movers_dn)} fall as far ",
  "({and_list(glue('{movers_dn$name}, {movers_dn$rank_eco} to {movers_dn$rank_nat}'))}). ",
  "The sea turtles show the mechanism most plainly: within their ecoregions, ",
  "{and_list(glue('{tt_eco$name} ({fmt(tt_eco$turtle_eco)})'))} ",
  "score highest for turtles; across the nation Gulf of America A scores {fmt(pa$turtle[pa$zone_key == 'GAA'])}, ",
  "the highest Alaska area {f1(max(pa$turtle[pa$region_key == 'AK'], na.rm = T))}, and {sum(is.na(pa$turtle))} of the {n_pa} areas hold too little turtle habitat to report.")
attribution_text <- glue(
  "Of the rules that distinguish v11 from v10, {and_list(glue('{tolower(head(attr_nat$rule, 3))} ',
  '(mean {f1(head(attr_nat$mean_abs, 3))} points, at most {f1(head(attr_nat$max_abs, 3))} in {pa_name[head(attr_nat$at, 3)]})'))} ",
  "move the national composite most. Taken together, the v10 to v11 change averages {f1(v10_v11$mean)} points ",
  "(largest {f1(v10_v11$max)}, {pa_name[v10_v11$at]}), and the ranking keeps ρ = {f2(v10_v11$rho)}")
cr <- comp_rho |> filter(comp != "primprod") |> arrange(rho_usa)
denom_comp_text <- glue("{tolower(comp_lab[cr$comp[1]])} (ρ = {f2(cr$rho_usa[1])} between the global and US rankings), ",
  "because many of the birds scored in US waters hold only a small fraction of their world range here")

# planning areas: scores derived from the published cell scores (cached) ----
derive_zone_scores <- function(ply, key) {
  f_zc <- glue("{DIR_MS}/zone_cell_{key}.parquet")
  if (!file_exists(f_zc)) {
    zc <- msens::zone_cells(ply, glue("{DER}/r_cellid_global.tif"), key)
    write_parquet(zc, f_zc)
  }
  zc <- read_parquet(f_zc)
  duckdb_register(con, "zc_tmp", zc, overwrite = T)
  q("
    WITH zc AS (SELECT zc.zone_key, zc.cell_id, zc.pct_covered / 100.0 p, cl.area_km2 a
                FROM zc_tmp zc JOIN cell cl USING (cell_id)),
    za AS (SELECT zone_key, sum(a * p) az FROM zc GROUP BY 1),
    cm AS (SELECT c.cell_id, m.metric_key, c.val FROM cell_metric c JOIN metric m USING (metric_seq)
           WHERE m.metric_key LIKE 'extrisk_%_v10_global' OR m.metric_key = 'primprod'),
    us_pp AS (SELECT sum(c.val * cl.area_km2) / (SELECT sum(area_km2) FROM cell WHERE in_usa) mean_usa
              FROM cm c JOIN cell cl USING (cell_id) WHERE c.metric_key = 'primprod' AND cl.in_usa),
    agg AS (SELECT zc.zone_key, cm.metric_key, sum(cm.val * zc.a * zc.p) num, sum(zc.a * zc.p) a_cov
            FROM zc JOIN cm USING (cell_id) GROUP BY ALL)
    SELECT agg.zone_key, agg.metric_key,
           CASE WHEN agg.metric_key = 'primprod' THEN 100 * (agg.num / za.az) / us_pp.mean_usa ELSE agg.num / za.az END v10,
           agg.a_cov / za.az coverage, za.az area_km2
    FROM agg JOIN za USING (zone_key) CROSS JOIN us_pp") |>
    mutate(comp = metric_key |> str_remove("^extrisk_") |> str_remove("_v10_global$"))
}
composite_of <- function(s) s |> filter(coverage >= KAPPA) |> group_by(zone_key) |>
  summarise(composite = mean(v10), n_components = n())
# the estimator, checked on the Program Areas against the published scores
s_pa <- derive_zone_scores(ply_pa, "programarea_key")
chk <- composite_of(s_pa) |> inner_join(zval("programarea_key", K_NAT), by = "zone_key")
stopifnot(nrow(chk) == 20, max(abs(chk$composite - chk$val) / chk$val) < 1e-6)
s_pl <- derive_zone_scores(ply_pl, "planarea_key")
pl <- s_pl |> filter(coverage >= KAPPA) |> select(zone_key, comp, v10) |>
  pivot_wider(names_from = comp, values_from = v10) |>
  left_join(composite_of(s_pl), by = "zone_key") |>
  left_join(s_pl |> distinct(zone_key, area_km2), by = "zone_key") |>
  left_join(st_drop_geometry(ply_pl), by = c("zone_key" = "planarea_key"))

# percent of the nation's risk-weighted importance per planning area (global denominator), from the cell shares
pl_pct_nation <- local({
  zc <- read_parquet(glue("{DIR_MS}/zone_cell_planarea_key.parquet"))
  duckdb_register(con, "zc_pl", zc, overwrite = T)
  q("
    WITH sh AS (SELECT c.cell_id, m.metric_key, c.val FROM cell_metric c JOIN metric m USING (metric_seq)
                WHERE m.metric_key LIKE 'extrisk_%_share_global'),
    us AS (SELECT sh.metric_key, sum(sh.val) tot FROM sh JOIN cell USING (cell_id) WHERE cell.in_usa GROUP BY 1)
    SELECT zc.zone_key, sh.metric_key, 100 * sum(sh.val * zc.pct_covered / 100.0) / any_value(us.tot) pct_nation
    FROM zc_pl zc JOIN sh USING (cell_id) JOIN us USING (metric_key) GROUP BY ALL") |>
    mutate(comp = metric_key |> str_remove("^extrisk_") |> str_remove("_share_global$"))
})
