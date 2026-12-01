# figures and tables for manuscript_mst_supplement.qmd ----
# needs data.R and figures.R sourced first.

SPP_EX <- tribble(
  ~sci,                       ~common,
  "Dermochelys coriacea",     "Leatherback sea turtle",
  "Lepidochelys kempii",      "Kemp's ridley sea turtle",
  "Megaptera novaeangliae",   "Humpback whale",
  "Eubalaena glacialis",      "North Atlantic right whale",
  "Balaena mysticetus",       "Bowhead whale",
  "Sterna dougallii",         "Roseate Tern")

assets <- q("SELECT t.scientific_name sci, t.ms_merge_key, a.ds_key, a.representation, a.asset_type, a.asset_url
             FROM native_asset a JOIN taxon t USING (ms_merge_key)") |>
  filter(sci %in% SPP_EX$sci)

# a raster from a COG url, cropped to a panel and projected (cached) ----
panel_raster_url <- function(url, key, p, res_m = 5000) {
  f <- glue("{DIR_MS}/rast_{key}_{make.names(p$panel)}.tif")
  if (!file_exists(f)) {
    r <- rast(paste0("/vsicurl/", url))
    if (p$xmin > p$xmax) {
      a <- tryCatch(crop(r, ext(p$xmin, 180, p$ymin, p$ymax)), error = \(e) NULL)
      b <- tryCatch(crop(r, ext(-180, p$xmax, p$ymin, p$ymax)), error = \(e) NULL)
      r <- if (is.null(a)) b else if (is.null(b)) shift(a, dx = -360) else merge(shift(a, dx = -360), b)
    } else r <- crop(r, ext(p$xmin, p$xmax, p$ymin, p$ymax))
    bb <- panel_bbox(p)
    tmpl <- rast(ext(bb$xmin, bb$xmax, bb$ymin, bb$ymax), resolution = res_m, crs = p$crs)
    writeRaster(project(r, tmpl, method = "near"), f, overwrite = T)
  }
  d <- as.data.frame(rast(f), xy = T, na.rm = T); names(d)[3] <- "val"; d
}

# Figure S1: one species through the merge (North Atlantic right whale, Gulf of America and Atlantic) ----
fig_s_species_steps <- function(sci = "Eubalaena glacialis") {
  p <- PANELS |> filter(panel == "Gulf of America and Atlantic")
  a <- assets |> filter(sci == !!sci, asset_type == "cog", representation %in% c("model", "merged") | ds_key == "ms_merge") |>
    distinct(ds_key, .keep_all = T)
  lab <- c(am = "AquaMaps suitability", rng_iucn = "IUCN range (mask)", ch_nmfs = "NMFS critical habitat",
           dps_nmfs = "Listed population segments", ca_nmfs = "NMFS core areas", ms_merge = "v11 merged surface")
  a <- a |> filter(ds_key %in% names(lab)) |> mutate(ord = match(ds_key, names(lab))) |> arrange(ord)
  gs <- map(seq_len(nrow(a)), \(i) {
    d <- panel_raster_url(a$asset_url[i], glue("sp_{make.names(sci)}_{a$ds_key[i]}"), p)
    bb <- panel_bbox(p)
    ggplot() + geom_raster(data = d, aes(x, y, fill = val)) +
      geom_sf(data = land_panel[[p$panel]], fill = "grey88", colour = "grey60", linewidth = 0.1) +
      geom_sf(data = to_panel(ply_eco |> filter(region_key %in% c("GA", "AT")), p), fill = NA, colour = "grey30", linewidth = 0.15) +
      coord_sf(crs = p$crs, xlim = c(bb$xmin, bb$xmax), ylim = c(bb$ymin, bb$ymax), expand = F, datum = NA) +
      scale_fill_viridis_c(option = "mako", direction = -1, limits = c(0, 100), name = "Value") +
      labs(title = glue("({letters[i]}) {lab[a$ds_key[i]]}")) + theme_void(base_size = 7) +
      theme(plot.title = element_text(face = "bold", size = 7), panel.border = element_rect(fill = NA, colour = "grey70", linewidth = 0.2))
  })
  wrap_plots(gs, ncol = 2) + plot_layout(guides = "collect")
}

# per-component figure: (a) cells, (b) planning areas (derived) ----
pl_sf <- ply_pl |> left_join(pl, by = c("planarea_key" = "zone_key"))
fig_s_component <- function(k) {
  key <- if (k == "primprod") "primprod" else glue("extrisk_{k}_v10_global")
  sc <- if (k == "primprod") scale_fill_viridis_c(option = "viridis", trans = "log10", name = "Productivity\n(cell value)", na.value = "grey85") else scale_lq()
  cells <- four_panels(rast_key = as.character(key), outline_sf = ply_pl, fill_scale = sc)
  pls <- four_panels(fill_sf = pl_sf |> mutate(v = .data[[k]]), fill_col = "v", label_sf = ply_pl, label_col = "planarea_key", fill_scale = scale_lq())
  wrap_elements(cells + plot_annotation(title = "(a) Cells", theme = theme(plot.title = element_text(size = 8, face = "bold")))) /
    wrap_elements(pls + plot_annotation(title = "(b) Planning areas (derived from the cell scores)", theme = theme(plot.title = element_text(size = 8, face = "bold"))))
}

# Figure: six species, global merged surfaces ----
fig_s_species_global <- function() {
  land_ll <- land
  gs <- map(seq_len(nrow(SPP_EX)), \(i) {
    u <- assets |> filter(sci == SPP_EX$sci[i], ds_key == "ms_merge", asset_type == "cog") |> pull(asset_url) |> head(1)
    f <- glue("{DIR_MS}/sp_global_{make.names(SPP_EX$sci[i])}.tif")
    if (!file_exists(f)) {
      r <- rast(paste0("/vsicurl/", u)); r <- aggregate(r, fact = 5, fun = "max", na.rm = T)
      writeRaster(r, f, overwrite = T)
    }
    r <- rast(f); d <- as.data.frame(r, xy = T, na.rm = T); names(d)[3] <- "val"
    e <- ext(r); xl <- c(max(-180, e$xmin - 5), min(180, e$xmax + 5)); yl <- c(max(-85, e$ymin - 5), min(85, e$ymax + 5))
    us <- tx_us |> filter(sp_scientific == SPP_EX$sci[i])
    ggplot() + geom_sf(data = land_ll, fill = "grey88", colour = NA) +
      geom_raster(data = d, aes(x, y, fill = val)) +
      coord_sf(xlim = xl, ylim = yl, expand = F, datum = NA) +
      scale_fill_viridis_c(option = "mako", direction = -1, limits = c(0, 100), name = "Merged\nvalue") +
      labs(title = glue("{SPP_EX$common[i]} ({pct(sum(us$share_global), 1)} of its range in US waters)")) +
      theme_void(base_size = 6.5) + theme(plot.title = element_text(face = "bold", size = 6.5),
                                          panel.border = element_rect(fill = NA, colour = "grey70", linewidth = 0.2))
  })
  wrap_plots(gs, ncol = 2) + plot_layout(guides = "collect")
}

# tables ----
tbl_s_history <- function() {
  d <- history |> transmute(Release = id, Date = if_else(kind == "agency", format(date, "%Y"), format(date, "%Y-%m-%d")),
                            Kind = recode(kind, agency = "agency method", major = "major release", minor = "release", patch = "patch of v7", branch = "branch"),
                            `What it introduced` = label, `The defect it answered` = fixed, Source = source)
  flextable(d) |> ft_base(7) |> flextable::width(j = 1:6, width = c(0.6, 0.65, 0.7, 2.0, 1.7, 0.85)) |> bold(i = ~ Kind == "major release", part = "body")
}
tbl_s_datasets <- function() {
  d <- ds_scored |> left_join(ds_taxa, by = "ds_key") |> arrange(response_type, desc(n_taxa)) |>
    transmute(Key = ds_key, Dataset = name_short, Type = response_type, `Scored taxa` = fmt(coalesce(n_taxa, 0L)),
              Citation = str_trunc(str_squish(coalesce(citation, "")), 260), Link = coalesce(link_info, ""))
  flextable(d) |> ft_base(6.5) |> flextable::width(j = 1:6, width = c(0.6, 1.2, 0.6, 0.45, 2.6, 1.05)) |> valign(valign = "top", part = "body")
}
tests_for <- function(fn) {
  td <- here("../msens/tests/testthat")
  if (!dir_exists(td)) return("")
  fs <- dir_ls(td, glob = "*.R"); hit <- fs[map_lgl(fs, \(f) any(grepl(fn, readLines(f, warn = F), fixed = T)))]
  paste(basename(hit), collapse = ", ")
}
tbl_s_rules <- function() {
  reg <- tribble(
    ~Rule,                          ~Since, ~fn,                         ~flag,
    "Range constrains suitability", "v2",   "merge_sql",                 NA,
    "Outside-EEZ exclusion",        "v6",   "merge_sql",                 NA,
    "Reporting floor (κ = 5%)",     "v7b",  "coverage_floor",            NA,
    "Per-cell risk (DPS rule)",     "v9",   "dps_sql",                   "turtle_rule",
    "Distribution share",           "v10",  "share_sql",                 NA,
    "Own sea-turtle models",        "v11",  "dps_sql",                   "turtle_suit",
    "Survey densities, calibrated", "v11",  "density_cal_factors_sql",   "fold_density",
    "2023 Atlantic seabird models", "v11",  "ingest",                    "nc_atl_source",
    "Occurrence gate",              "v11",  "occurrence_rule",           "occ_rule",
    "Encounter weight",             "v11",  "encounter_weight",          "region_weight",
    "Productivity over the year",   "v11",  "vgpm_annual_integrate",     "vgpm_integrated",
    "Single counting, mean fill",   "v11",  "merge_sql",                 NA)
  d <- reg |> rowwise() |> mutate(Tests = tests_for(fn)) |> ungroup() |>
    left_join(attr_sum |> filter(score == "national") |> select(flag, nat_mean = mean_abs, nat_max = max_abs, at), by = "flag") |>
    left_join(attr_sum |> filter(score == "within") |> select(flag, eco_mean = mean_abs), by = "flag") |>
    transmute(Rule, Since, Function = glue("msens::{fn}()"), `Unit tests (msens)` = Tests,
              `National mean |Δ|` = if_else(is.na(nat_mean), "", f1(nat_mean)),
              `National max |Δ| (at)` = if_else(is.na(nat_max), "", glue("{f1(nat_max)} ({at})")),
              `Within-ecoregion mean |Δ|` = if_else(is.na(eco_mean), "", f1(eco_mean)))
  flextable(d) |> ft_base(6.5) |> flextable::width(j = 1:7, width = c(1.3, 0.35, 1.25, 1.9, 0.55, 0.7, 0.6)) |> valign(valign = "top", part = "body")
}
tbl_s_zones <- function(d, region_order) {  # planning areas or ecoregions, same styling as Table 4
  ks <- c(COMP_SP, "primprod")
  d <- d |> mutate(region_key = factor(region_key, region_order)) |> arrange(region_key, desc(composite)) |>
    mutate(rank = rank(-composite))
  show <- d |> transmute(Area = glue("{name} ({zone_key})"))
  for (k in ks) show[[k]] <- ifelse(is.na(d[[k]]), "n/r", ifelse(d[[k]] < 10, f1(d[[k]]), fmt(d[[k]])))
  show$composite <- glue("{fmt(d$composite)} ({d$rank})")
  ft <- flextable(show) |> set_header_labels(composite = "Composite (rank)") |>
    flextable::compose(part = "header", j = ks, value = as_paragraph(as_image(src = unname(icon_png[ks]), width = 0.2, height = 0.2), "\n",
                                                                       as_chunk(unname(comps$short[match(ks, comps$key)])))) |>
    ft_base(6.5) |> flextable::width(j = seq_len(ncol(show)), width = c(1.6, rep(0.5, length(ks)), 0.75)) |>
    flextable::align(j = 2:ncol(show), align = "center", part = "all")
  for (k in c(ks, "composite")) {
    ft <- bg(ft, j = k, bg = lq_hex(d[[k]]), part = "body")
    dark <- which(!is.na(d[[k]]) & (d[[k]] < 12 | d[[k]] > 900))
    if (length(dark)) ft <- flextable::color(ft, i = dark, j = k, color = "white", part = "body")
  }
  brk <- which(diff(as.integer(d$region_key)) != 0)
  if (length(brk)) ft <- hline(ft, i = brk, border = fp_border(color = "grey50", width = 0.5))
  ft
}
pl_tbl_data <- pl |> mutate(name = coalesce(planarea_name, zone_key),
                            region_key = case_when(zone_key %in% c("HAW", "GUA", "AMS", "HOW", "JAR", "JOH", "PAL", "WAK") ~ "PI",
                                                   zone_key == "PUR" ~ "AT", TRUE ~ region_key))
eco_tbl_data <- eco |> left_join(st_drop_geometry(ply_eco) |> select(ecoregion_key, region_key), by = c("zone_key" = "ecoregion_key"))
tbl_s_top_species <- function(n = 10) {
  d <- q("SELECT sp_cat, sp_common, sp_scientific, er_code, share_global, pct_cat FROM zone_taxon
          WHERE zone_fld = 'subregion_key' AND zone_value = 'USA'") |>
    group_by(sp_cat) |> slice_max(pct_cat, n = n, with_ties = F) |> ungroup() |>
    left_join(comps |> select(sp_cat = key, order), by = "sp_cat") |> arrange(order, desc(pct_cat)) |>
    mutate(icon = unname(icon_png[sp_cat]), ic = "")
  flextable(d, col_keys = c("ic", "sp_common", "sp_scientific", "er_code", "share_global", "pct_cat")) |>
    set_header_labels(ic = "", sp_common = "Species", sp_scientific = "Scientific name", er_code = "Risk (governing)",
                      share_global = "Share of its world range in US waters", pct_cat = "Share of the component's US importance") |>
    flextable::compose(j = "ic", value = as_paragraph(as_image(src = icon, width = 0.2, height = 0.2))) |>
    set_formatter(share_global = \(x) pct(x, 1), pct_cat = \(x) paste0(f1(x), "%")) |>
    italic(j = "sp_scientific", part = "body") |>
    ft_base(6.5) |> flextable::width(j = 1:6, width = c(0.3, 1.7, 1.6, 0.8, 1.0, 1.0)) |>
    flextable::align(j = 5:6, align = "right", part = "all") |>
    hline(i = which(diff(d$order) != 0), border = fp_border(color = "grey60", width = 0.5))
}
tbl_s_species_pa <- function(n = 5) {
  d <- q(glue("SELECT sp_scientific, zone_value, share_global, avg_suit FROM zone_taxon
               WHERE zone_fld = 'programarea_key' AND sp_scientific IN ({paste0(\"'\", SPP_EX$sci, \"'\", collapse = ',')})")) |>
    group_by(sp_scientific) |> slice_max(share_global, n = n, with_ties = F) |> ungroup() |>
    left_join(SPP_EX, by = c("sp_scientific" = "sci")) |>
    left_join(pa |> select(zone_value = zone_key, name), by = "zone_value") |>
    mutate(common = factor(common, SPP_EX$common)) |> arrange(common, desc(share_global)) |>
    transmute(Species = as.character(common), `Program Area` = name, `Share of world range` = pct(share_global, 2))
  flextable(d) |> merge_v(j = "Species") |> ft_base(7) |> flextable::width(j = 1:3, width = c(1.8, 1.8, 1.3)) |>
    valign(j = 1, valign = "top", part = "body") |> flextable::align(j = 3, align = "right", part = "all")
}
tbl_s_occ <- function() {
  d <- occ_pairs |> filter(sp_cat == "turtle" | grepl("Right Whale", common_name, ignore.case = T)) |>
    arrange(common_name, zone_key) |>
    transmute(Species = common_name, Ecoregion = zone_key, `Blocks searched` = fmt(n_searched), `Blocks with a record` = fmt(n_occupied),
              Records = fmt(n_records), `v11 verdict` = if_else(gated, "gated (dropped)", glue("weight {formatC(w, format = 'f', digits = 3)}")))
  flextable(d) |> merge_v(j = "Species") |> ft_base(7) |> flextable::width(j = 1:6, width = c(1.6, 0.7, 0.8, 0.8, 0.6, 1.2)) |>
    valign(j = 1, valign = "top", part = "body")
}
tbl_s_attr <- function() {
  d <- attr_sum |> filter(flag != "components_v11") |> select(rule, score, mean_abs, max_abs, at) |>
    pivot_wider(names_from = score, values_from = c(mean_abs, max_abs, at)) |> arrange(desc(mean_abs_national)) |>
    transmute(Rule = rule, `National mean |Δ|` = f2(mean_abs_national), `National max |Δ|` = f1(max_abs_national), `at` = pa_name[at_national],
              `Within mean |Δ|` = f2(mean_abs_within), `Within max |Δ|` = f1(max_abs_within), `at ` = pa_name[at_within])
  d <- bind_rows(d, tibble(Rule = "Whole change, v10 to v11", `National mean |Δ|` = f2(v10_v11$mean), `National max |Δ|` = f1(v10_v11$max),
                           at = pa_name[v10_v11$at], `Within mean |Δ|` = "", `Within max |Δ|` = "", `at ` = ""))
  flextable(d) |> ft_base(7) |> flextable::width(j = 1:7, width = c(1.9, 0.7, 0.7, 1.0, 0.7, 0.7, 1.0)) |> bold(i = nrow(d), part = "body")
}
tbl_s_denom <- function() {
  d <- comp_rho |> transmute(Component = comp_lab[comp], `Program Areas reported` = n,
                             `ρ global vs US` = f2(rho_usa), `ρ national vs within-ecoregion` = f2(rho_eco))
  flextable(d) |> ft_base(7.5) |> flextable::width(j = 1:4, width = c(1.4, 1.1, 1.0, 1.4))
}
tbl_s_glossary <- function() {
  d <- tribble(
    ~Term, ~Meaning,
    "Program Area", "One of the 20 areas of the 11th National OCS Program's first proposal (Gulf of America A and B cut across three planning areas).",
    "Planning area", "One of the 27 OCS planning areas (with 9 territorial units, 36 units that cover US waters).",
    "Ecoregion", "One of 12 regions within which the legacy score is rescaled from 0 to 100.",
    "Merged surface", "One value per cell for a taxon, from all its inputs by the rules of Table 2.",
    "Extinction-risk weight", "The governing 1-100 score (ESA listing over the Red List; MMPA and MBTA floors), per cell for listed segments.",
    "Species share", "The fraction of a species' whole modeled range (value × area) that a cell or zone holds.",
    "National score", "A location quotient: a zone's share of the nation's risk-weighted importance divided by its share of the nation's area (100 = average).",
    "Within-ecoregion score", "The legacy min-max score, 0-100 inside each ecoregion; comparable only within one ecoregion.",
    "Denominator", "What a species' value is divided by: its global range (headline), its US range, or nothing (pooled).",
    "Not reportable (n/r)", "A component whose scored cells cover less than 5% of a zone; left out of the composite, never zero.",
    "Occurrence gate / weight", "A species dropped from (gate) or down-weighted in (weight) an ecoregion by its OBIS record rate under searched effort.",
    "Switch (flag)", "A rule's on/off setting; with every switch at its control value a release reproduces its parent.")
  flextable(d) |> ft_base(7.5) |> flextable::width(j = 1:2, width = c(1.5, 5.0)) |> bold(j = 1, part = "body") |> valign(valign = "top", part = "body")
}
TABLE_SLOTS$s_zones_pl  <- \() tbl_s_zones(pl_tbl_data, c("AK", "PA", "PI", "GA", "AT"))
TABLE_SLOTS$s_zones_eco <- \() tbl_s_zones(eco_tbl_data, c("AK", "PA", "GA", "AT"))
TABLE_SLOTS$s_top       <- \() tbl_s_top_species()
