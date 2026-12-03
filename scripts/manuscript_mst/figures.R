# figures and tables for manuscript_mst.qmd and its supplement ----
# needs scripts/manuscript_mst/data.R sourced first. Maps are drawn as four regional panels, each in its own
# equal-area projection; cell rasters are cropped from v11's published score COGs (FULL subregion: the USA COG
# drops ~2 % of coastal cells) and cached under DIR_MS.

theme_ms <- function(base = 8) theme_minimal(base_size = base) +
  theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold", size = base + 1),
        plot.title.position = "plot", legend.title = element_text(size = base - 0.5))

# diverging scale on log10(score / 100): below the national average blue, above red ----
LQ_BREAKS <- c(5, 20, 100, 500, 2000)
LQ_STOPS  <- c(5, 20, 50, 100, 200, 500, 2000)   # log-symmetric about 100 (the national average)
LQ_COLS   <- c("#2166ac", "#67a9cf", "#d1e5f0", "#f7f7f7", "#fddbc7", "#ef8a62", "#b2182b")
scale_lq <- function(aes = "fill", name = "Score\n(100 = national\naverage)", limits = c(5, 2000)) {
  f <- if (aes == "fill") scale_fill_gradientn else scale_colour_gradientn
  f(name = name, colours = LQ_COLS,
    values = scales::rescale(log10(LQ_STOPS), from = log10(limits)),
    trans = "log10", limits = limits, breaks = LQ_BREAKS, labels = comma, oob = squish, na.value = "grey85")
}
lq_hex <- function(x, limits = c(5, 2000)) {  # the same ramp as hex, for table cells
  pal <- colorRamp(LQ_COLS)
  v <- scales::rescale(log10(pmin(pmax(x, limits[1]), limits[2])), from = log10(limits))
  stops <- scales::rescale(log10(LQ_STOPS), from = log10(limits))
  pos <- approx(stops, seq(0, 1, length.out = 7), xout = v)$y
  out <- rep("#FFFFFF", length(x)); ok <- !is.na(pos)
  out[ok] <- rgb(pal(pos[ok]), maxColorValue = 255); out
}

# panels ----
PANELS <- tribble(
  ~panel,                          ~xmin,  ~xmax,  ~ymin, ~ymax, ~crs,
  "Alaska",                         167,   -129,    47.5,  75.5, "EPSG:3338",
  "Pacific coast",                 -131,   -116.5,  30.5,  49.5, "+proj=aea +lat_0=40 +lon_0=-123.5 +lat_1=34 +lat_2=46 +datum=WGS84",
  "Hawaii",                        -161.5, -153.5,  18,    23.5, "+proj=aea +lat_0=20.5 +lon_0=-157.5 +lat_1=19 +lat_2=22 +datum=WGS84",
  "Gulf of America and Atlantic",   -98,    -64,    17,    45.5, "+proj=aea +lat_0=31 +lon_0=-81 +lat_1=24 +lat_2=40 +datum=WGS84")
lon360 <- function(x) ifelse(x < 0, x + 360, x)
panel_bbox <- function(p) {  # the panel rectangle in its own projection
  xs <- if (p$xmin > p$xmax) seq(p$xmin, p$xmax + 360, length.out = 60) else seq(p$xmin, p$xmax, length.out = 60)
  ys <- seq(p$ymin, p$ymax, length.out = 30)
  pts <- rbind(cbind(xs, p$ymin), cbind(p$xmax + ifelse(p$xmin > p$xmax, 360, 0), ys), cbind(rev(xs), p$ymax), cbind(p$xmin, rev(ys)))
  st_bbox(st_transform(st_sfc(st_polygon(list(rbind(pts, pts[1, ]))), crs = 4326), p$crs))
}
land <- ne_countries(scale = 50, returnclass = "sf") |> select(geometry)
crop_ll <- function(x, xmin, xmax, ymin, ymax) {  # spherical crop in lon/lat (planar cropping of world polygons leaves stripes)
  old <- sf_use_s2(); suppressMessages(sf_use_s2(TRUE)); on.exit(suppressMessages(sf_use_s2(old)))
  bb <- st_as_sfc(st_bbox(c(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), crs = 4326))
  suppressWarnings(st_intersection(st_make_valid(x), bb)) |> st_collection_extract("POLYGON")
}
to_panel <- function(x, p, margin = 10) {  # vector layer into a panel: spherical crop (split at the antimeridian for Alaska), then project
  x <- st_transform(x, 4326)
  if (p$xmin > p$xmax) {
    a <- crop_ll(x, p$xmin - margin, 180, p$ymin - margin, min(p$ymax + margin, 89.9))
    b <- crop_ll(x, -180, p$xmax + margin, p$ymin - margin, min(p$ymax + margin, 89.9))
    if (nrow(a)) a <- st_set_geometry(a, st_geometry(a) + c(-360, 0)) |> st_set_crs(4326)
    x <- rbind(a, b)
  } else x <- crop_ll(x, p$xmin - margin, p$xmax + margin, p$ymin - margin, min(p$ymax + margin, 89.9))
  st_transform(x, p$crs)
}
land_panel <- map(seq_len(nrow(PANELS)), \(i) to_panel(land, PANELS[i, ])) |> setNames(PANELS$panel)

# cell raster of one metric in one panel, cached ----
cog_url <- function(metric_key) {
  m <- man$metrics |> filter(metric_key == !!metric_key, subregion_key == "FULL")
  stopifnot(nrow(m) == 1); m$cog
}
panel_raster <- function(metric_key, p, res_m = 5000) {
  f <- glue("{DIR_MS}/rast_{metric_key}_{make.names(p$panel)}.tif")
  if (!file_exists(f)) {
    r <- rast(paste0("/vsicurl/", cog_url(metric_key)))
    if (p$xmin > p$xmax) {
      a <- crop(r, ext(p$xmin, 180, p$ymin, p$ymax)); b <- crop(r, ext(-180, p$xmax, p$ymin, p$ymax))
      a <- shift(a, dx = -360); r <- merge(a, b)
    } else r <- crop(r, ext(p$xmin, p$xmax, p$ymin, p$ymax))
    bb <- panel_bbox(p)
    tmpl <- rast(ext(bb$xmin, bb$xmax, bb$ymin, bb$ymax), resolution = res_m, crs = p$crs)
    writeRaster(project(r, tmpl, method = "near"), f, overwrite = T)
  }
  d <- as.data.frame(rast(f), xy = T, na.rm = T); names(d)[3] <- "val"; d
}

# one map panel: optional raster, polygons (fill or outline), labels ----
map_panel <- function(p, rast_key = NULL, fill_sf = NULL, fill_col = NULL, outline_sf = NULL, label_sf = NULL,
                      label_col = NULL, fill_scale = NULL, title = p$panel, base = 7) {
  bb <- panel_bbox(p)
  g <- ggplot()
  if (!is.null(rast_key)) g <- g + geom_raster(data = panel_raster(rast_key, p), aes(x, y, fill = val))
  if (!is.null(fill_sf)) {
    fs <- to_panel(fill_sf, p)
    g <- g + geom_sf(data = fs, aes(fill = .data[[fill_col]]), colour = "white", linewidth = 0.15)
  }
  g <- g + geom_sf(data = land_panel[[p$panel]], fill = "grey88", colour = "grey60", linewidth = 0.1)
  if (!is.null(outline_sf)) g <- g + geom_sf(data = to_panel(outline_sf, p), fill = NA, colour = "grey20", linewidth = 0.25)
  if (!is.null(label_sf)) {
    lp <- to_panel(label_sf, p)
    lp <- if (nrow(lp)) lp |> group_by(.data[[label_col]]) |> summarise(.groups = "drop") |> st_point_on_surface() |> suppressWarnings() else lp
    if (nrow(lp)) lp <- cbind(lp, st_coordinates(lp)) |> filter(X > bb$xmin, X < bb$xmax, Y > bb$ymin, Y < bb$ymax)
    if (nrow(lp) && "X" %in% names(lp)) g <- g + geom_text_repel(data = lp, aes(X, Y, label = .data[[label_col]]), size = base / 3.2,
                                           min.segment.length = 0.2, segment.size = 0.2, bg.colour = "white", bg.r = 0.12, seed = 1)
  }
  g <- g + coord_sf(crs = p$crs, xlim = c(bb$xmin, bb$xmax), ylim = c(bb$ymin, bb$ymax), expand = F, datum = NA) +
    labs(title = title, x = NULL, y = NULL) + theme_void(base_size = base) +
    theme(plot.title = element_text(size = base, face = "bold", hjust = 0), panel.border = element_rect(fill = NA, colour = "grey70", linewidth = 0.2))
  if (!is.null(fill_scale)) g <- g + fill_scale
  g
}
four_panels <- function(...) {
  gs <- map(seq_len(nrow(PANELS)), \(i) map_panel(PANELS[i, ], ...))
  (gs[[1]] | gs[[4]]) / (gs[[2]] | gs[[3]]) + plot_layout(heights = c(1.15, 1), guides = "collect")
}

# Figure: timeline ----
fig_timeline <- function() {
  h <- history |> mutate(
    row = rev(seq_len(n())),
    era = case_when(kind == "agency" ~ "Before the toolkit", id == "v1" ~ "First release",
                    id %in% c("v8", "v9", "v10", "v11") ~ "A national, attributed index", TRUE ~ "One defect, one rule"),
    era = factor(era, c("Before the toolkit", "First release", "One defect, one rule", "A national, attributed index")),
    shape = case_when(kind == "agency" ~ "agency", kind == "major" ~ "major", kind %in% c("patch", "branch") ~ "patch", TRUE ~ "minor"),
    when = if_else(kind == "agency", format(date, "%Y"), format(date, "%b %Y")))
  bands <- h |> group_by(era) |> summarise(ymin = min(row) - 0.5, ymax = max(row) + 0.5, n = n()) |>
    mutate(lab = map2_chr(as.character(era), n, \(e, k) str_wrap(e, if (k < 3) 8 else 18)))
  X <- c(era = 0.15, date = 0.55, spine = 1.75, id = 2.0, label = 2.85, fixed = 7.05, end = 10.6)
  ggplot(h, aes(y = row)) +
    geom_rect(data = bands, aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax, fill = era), inherit.aes = F, alpha = 0.45) +
    geom_text(data = bands, aes(x = X["era"], y = (ymin + ymax) / 2, label = lab), inherit.aes = F,
              angle = 90, size = 2.1, fontface = "bold", colour = "grey30", lineheight = 0.85) +
    annotate("segment", x = X["spine"], xend = X["spine"], y = min(h$row), yend = max(h$row), colour = "grey55", linewidth = 0.4) +
    geom_point(aes(x = X["spine"], shape = shape, size = shape), fill = "#1F3B57", colour = "#1F3B57", stroke = 0.6) +
    geom_text(aes(x = X["date"], label = when), hjust = 0, size = 2.2, colour = "grey30") +
    geom_text(aes(x = X["id"], label = id, fontface = if_else(kind == "major", "bold", "plain")), hjust = 0, size = 2.3) +
    geom_text(aes(x = X["label"], label = label, fontface = if_else(kind == "major", "bold", "plain")), hjust = 0, size = 2.2) +
    geom_text(aes(x = X["fixed"], label = fixed), hjust = 0, size = 2.1, colour = "grey30", fontface = "italic") +
    annotate("text", x = X[c("date", "id", "label", "fixed")], y = max(h$row) + 1, label = c("Date", "Release", "What it introduced", "The defect it answered"),
             hjust = 0, size = 2.2, fontface = "bold") +
    scale_shape_manual(values = c(agency = 22, major = 21, minor = 21, patch = 1), guide = "none") +
    scale_size_manual(values = c(agency = 2, major = 3.2, minor = 1.8, patch = 1.8), guide = "none") +
    scale_fill_manual(values = c("#e8e1d4", "#d6e4f0", "#eef2f6", "#dcecdf"), guide = "none") +
    scale_x_continuous(limits = c(0, X["end"]), expand = c(0, 0)) +
    scale_y_continuous(limits = c(0.4, max(h$row) + 1.5), expand = c(0, 0)) +
    theme_void(base_size = 7)
}

# Figure: study area and zones ----
fig_areas <- function() {
  eco <- ply_eco |> mutate(eco_fill = ecoregion_key)
  pal <- setNames(colorRampPalette(c("#cfe3ea", "#e7dcc8", "#d8e7d0", "#e5d3e0", "#f1e6c6", "#d3dbe9"))(nrow(eco)), eco$ecoregion_key)
  four_panels(fill_sf = eco, fill_col = "eco_fill", outline_sf = ply_pa, label_sf = ply_pa, label_col = "programarea_key",
              fill_scale = scale_fill_manual(values = pal, guide = "none"))
}

# Figure: national picture ----
fig_national <- function() {
  maps <- four_panels(rast_key = K_NAT, outline_sf = ply_pa, fill_scale = scale_lq())
  d <- pa |> mutate(name = factor(name, rev(name)), region = factor(region_key, c("AK", "PA", "GA"), c("Alaska", "Pacific", "Gulf of America")))
  lol <- ggplot(d, aes(composite, name, colour = region)) +
    geom_vline(xintercept = 100, linetype = 2, colour = "grey50", linewidth = 0.3) +
    geom_segment(aes(x = 100, xend = composite, yend = name), linewidth = 0.5) + geom_point(size = 1.6) +
    scale_x_log10(breaks = c(20, 50, 100, 200, 500)) +
    scale_colour_manual(values = c(Alaska = "#3b6ea5", Pacific = "#c26a2e", `Gulf of America` = "#5d9b4f"), name = NULL) +
    labs(x = "National composite (log scale; 100 = national average)", y = NULL, title = "(b) Program Areas") +
    theme_ms(7) + theme(legend.position = "top")
  wrap_elements(maps + plot_annotation(title = "(a) Cells of US waters", theme = theme(plot.title = element_text(size = 8, face = "bold")))) /
    lol + plot_layout(heights = c(2.1, 1))
}

# Figure: normalization ----
fig_normalization <- function() {
  d <- pa |> mutate(move = case_when(rank_eco - rank_nat >= 5 ~ "rises 5+", rank_nat - rank_eco >= 5 ~ "falls 5+", TRUE ~ "within 4"))
  cols <- c(`rises 5+` = "#b2182b", `falls 5+` = "#2166ac", `within 4` = "grey65")
  slope <- ggplot(d) +
    geom_segment(aes(x = 1, xend = 2, y = rank_eco, yend = rank_nat, colour = move), linewidth = 0.6) +
    geom_point(aes(1, rank_eco, colour = move), size = 1.2) + geom_point(aes(2, rank_nat, colour = move), size = 1.2) +
    geom_text(aes(0.95, rank_eco, label = name), hjust = 1, size = 2.2) +
    geom_text(aes(2.05, rank_nat, label = name), hjust = 0, size = 2.2) +
    scale_y_reverse(breaks = c(1, 5, 10, 15, 20)) + scale_x_continuous(limits = c(0.35, 2.65), breaks = c(1, 2),
      labels = c("Within its\necoregion", "Across the\nnation")) +
    scale_colour_manual(values = cols, name = NULL) +
    labs(x = NULL, y = "Rank of the composite", title = "(a) Composite") + theme_ms(7) + theme(legend.position = "bottom", panel.grid = element_blank())
  t <- pa |> filter(!is.na(turtle_eco), !is.na(turtle)) |> mutate(nat = turtle, nr = F)
  turt <- ggplot(t, aes(turtle_eco, nat)) +
    geom_hline(yintercept = 100, linetype = 2, colour = "grey50", linewidth = 0.3) +
    geom_point(aes(colour = region_key, shape = nr), size = 1.8) +
    geom_text_repel(aes(label = name), size = 2.1, seed = 2, min.segment.length = 0.1, segment.size = 0.2) +
    scale_y_log10(breaks = c(0.1, 1, 10, 100, 1000), labels = c("0.1", "1", "10", "100", "1,000")) +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), guide = "none") +
    scale_colour_manual(values = c(AK = "#3b6ea5", PA = "#c26a2e", GA = "#5d9b4f"), labels = c(AK = "Alaska", PA = "Pacific", GA = "Gulf of America"), name = NULL) +
    labs(x = "Within-ecoregion score (0–100)", y = "National score (log; 100 = national average)", title = "(b) Sea turtles") +
    theme_ms(7) + theme(legend.position = "bottom")
  slope | turt
}

# Figure: attribution ----
fig_attribution <- function() {
  d <- attr_long |> filter(score == "national", flag != "components_v11") |>
    left_join(st_drop_geometry(ply_pa) |> select(zone_key = programarea_key, region_key), by = "zone_key")
  ord <- attr_nat |> filter(flag != "components_v11") |> arrange(mean_abs) |> pull(rule)
  s <- attr_nat |> filter(flag != "components_v11")
  lab_y <- setNames(glue("{s$rule}\nmean |Δ| {f1(s$mean_abs)}, max {f1(s$max_abs)}"), s$rule)
  d$rule <- factor(d$rule, ord, lab_y[ord]); s$rule <- factor(s$rule, ord, lab_y[ord])
  lab <- d |> group_by(rule) |> slice_max(abs(d), n = 1, with_ties = F) |> ungroup()
  ggplot(d, aes(d, rule)) +
    geom_vline(xintercept = 0, colour = "grey50", linewidth = 0.3) +
    geom_point(aes(colour = region_key), position = position_jitter(height = 0.15, seed = 3), size = 1.3, alpha = 0.85) +
    geom_text(data = lab, aes(label = pa_name[zone_key]), size = 2.1, vjust = -0.9) +
    scale_colour_manual(values = c(AK = "#3b6ea5", PA = "#c26a2e", GA = "#5d9b4f"), labels = c(AK = "Alaska", PA = "Pacific", GA = "Gulf of America"), name = NULL) +
    labs(x = "Change in the national composite owned by the rule (points; candidate minus the run without it)", y = NULL) +
    theme_ms(7) + theme(legend.position = "top")
}

# Figure: denominators ----
fig_denominators <- function() {
  one <- function(y, lab) {
    r <- spear(pa$composite, pa[[y]])
    ggplot(pa, aes(composite, .data[[y]])) +
      geom_abline(slope = 1, intercept = 0, colour = "grey60", linetype = 2, linewidth = 0.3) +
      geom_point(aes(colour = region_key), size = 1.5) +
      geom_text_repel(aes(label = zone_key), size = 2, seed = 4, segment.size = 0.2, min.segment.length = 0.1) +
      scale_x_log10() + scale_y_log10() +
      scale_colour_manual(values = c(AK = "#3b6ea5", PA = "#c26a2e", GA = "#5d9b4f"), labels = c(AK = "Alaska", PA = "Pacific", GA = "Gulf of America"), name = NULL) +
      labs(x = "Global denominator (headline)", y = lab, title = glue("{lab}: ρ = {f2(r)}")) + theme_ms(7)
  }
  (one("composite_usa", "US denominator") | one("composite_pooled", "Pooled (no normalization)")) +
    plot_layout(guides = "collect") & theme(legend.position = "bottom")
}

# tables (flextable) ----
# Quarto's Word writer drops images inside flextables (icons, inline histograms). A table that carries images is
# written as a one-cell SLOT here, so Quarto still numbers and captions it, and postprocess_docx.R replaces the slot
# with the real table through officer, which keeps the images. TABLE_SLOTS maps each slot to its builder.
ft_slot <- function(key) flextable(data.frame(slot = glue("TBLSLOT-{key}-END"))) |> delete_part(part = "header")
TABLE_SLOTS <- list()
ft_base <- function(ft, size = 7.5) ft |> fontsize(size = size, part = "all") |> font(fontname = "Calibri", part = "all") |>
  padding(padding.top = 1, padding.bottom = 1, padding.left = 2, padding.right = 2, part = "all") |>
  border_remove() |> hline_top(border = fp_border(width = 1), part = "header") |> hline_bottom(border = fp_border(width = 0.75), part = "header") |>
  hline_bottom(border = fp_border(width = 1), part = "body") |> valign(valign = "center", part = "all") |> set_table_properties(layout = "fixed")

tbl_datasets <- function() {
  d <- ds_scored |> left_join(ds_taxa, by = "ds_key") |>
    mutate(type = factor(response_type, c("suitability", "range", "density")), n_taxa = coalesce(n_taxa, 0L)) |>
    arrange(type, desc(n_taxa)) |>
    transmute(Type = str_to_sentence(as.character(type)), Dataset = name_short, Key = ds_key, `Scored taxa` = fmt(n_taxa))
  flextable(d) |> merge_v(j = "Type") |> ft_base() |> flextable::width(j = 1:4, width = c(0.9, 3.6, 1.1, 0.8)) |> flextable::align(j = 4, align = "right", part = "all") |>
    valign(j = 1, valign = "top", part = "body") |> hline(i = which(diff(as.integer(factor(d$Type, unique(d$Type)))) != 0), border = fp_border(color = "grey70", width = 0.5))
}

tbl_rules <- function() {
  d <- tribble(
    ~Rule,                          ~`What it does`,                                                                                          ~`Why`,                                                                            ~Since, ~Function,
    "Range constrains suitability", "Drops suitability outside a species' expert range; 'has a range' decided globally",                      "AquaMaps envelopes over-predict (walrus in the Atlantic)",                         "v2",   "merge_sql()",
    "Single counting",              "Range cell valued by suitability; unmodeled range cells take the species' mean",                         "Risk was counted twice (er² / 100 in unmodeled cells)",                         "v11",  "merge_sql(basis = 'cell')",
    "Per-cell risk",                "Listed population segments carry their status in their critical habitat, the species' baseline elsewhere", "Species-wide status from segments outside US waters (humpback a flat 100)",      "v9",   "dps_sql()",
    "Own sea-turtle models",        "OBIS-method ensemble replaces AquaMaps for the six turtles",                                              "Turtle surfaces were a risk weight, not a distribution",                         "v11",  "dps_sql()",
    "Survey densities",             "Density replaces suitability inside each survey's domain, calibrated to the surface it replaces",         "Survey knowledge of pattern where it exists",                                    "v11",  "density_cal_factors_sql()",
    "Occurrence gate",              "Drops a species from an ecoregion with no record where searched, if the absence is significant",           "Species placed where they have never been recorded",                             "v11",  "occurrence_rule()",
    "Encounter weight",             "Down-weights a species where recorded at a lower rate than elsewhere",                                     "A drop is too blunt where a species is rare but present",                        "v11",  "encounter_weight()",
    "Outside-EEZ exclusion",        "Excludes species whose expert range lies wholly outside US waters",                                       "Guiana dolphin and harbor seal in the Gulf",                                     "v6",   "merge_sql()",
    "Reporting floor",              "A component covering < 5% of a zone is not reported (never zero)",                                         "Unstable quotients from slivers of habitat",                                     "v7b",  "coverage_sql()",
    "Productivity over the year",   "Months without a satellite retrieval count as zero",                                                      "Arctic productivity roughly doubled",                                            "v11",  "vgpm_annual_integrate()")
  flextable(d) |> ft_base(7) |> flextable::width(j = 1:5, width = c(1.15, 2.25, 1.75, 0.4, 1.0)) |> bold(j = 1, part = "body") |>
    valign(valign = "top", part = "body")
}

er_class <- function(code) case_when(
  str_detect(code, "^(NMFS|FWS):(EN|TN)") ~ "ESA listed",
  str_detect(code, "^IUCN:(CR|EN|VU)") ~ "IUCN threatened",
  TRUE ~ "other")
tbl_coverage <- function() {
  d <- tx_sc |> left_join(inputs, by = "mdl_key") |> mutate(er = er_class(extrisk_code)) |>
    group_by(key = sp_cat) |>
    summarise(n = n(), suit_only = mean(suit_only %in% TRUE), range = mean(has_range %in% TRUE), dens = sum(has_dens %in% TRUE),
              esa = mean(er == "ESA listed"), iucn = mean(er == "IUCN threatened"), f_med = median(f_us, na.rm = T),
              f = list(f_us[!is.na(f_us)])) |>
    left_join(comps |> select(key, label, order), by = "key") |> arrange(order) |>
    mutate(icon = unname(icon_png[key]), ic = "", hist = "")
  d$gg <- map(seq_len(nrow(d)), \(i) ggplot(data.frame(v = log10(pmax(d$f[[i]], 1e-5))), aes(v)) +
    geom_histogram(bins = 20, fill = comp_col[d$key[i]], colour = NA) + geom_vline(xintercept = -2, linewidth = 0.25, colour = "grey30") +
    scale_x_continuous(limits = c(-5.2, 0.2)) + theme_void())
  flextable(d, col_keys = c("ic", "label", "n", "suit_only", "range", "dens", "esa", "iucn", "f_med", "hist")) |>
    set_header_labels(ic = "", label = "Component", n = "Taxa", suit_only = "Suitability only", range = "Expert range",
                      dens = "Survey density (taxa)", esa = "ESA listed", iucn = "IUCN threatened", f_med = "Median US share of range",
                      hist = "US share of range (log10; line = 1%)") |>
    flextable::compose(j = "ic", value = as_paragraph(as_image(src = icon, width = 0.26, height = 0.26))) |>
    flextable::compose(j = "hist", value = as_paragraph(gg_chunk(value = gg, width = 1.3, height = 0.28))) |>
    colformat_int(j = "n", big.mark = ",") |>
    set_formatter(suit_only = \(x) pct(x), range = \(x) pct(x), esa = \(x) pct(x, 1), iucn = \(x) pct(x, 1), f_med = \(x) pct(x, 1)) |>
    ft_base(7.5) |> flextable::width(j = 1:10, width = c(0.32, 0.95, 0.5, 0.6, 0.55, 0.6, 0.5, 0.6, 0.6, 1.35)) |>
    flextable::align(j = 3:9, align = "right", part = "all")
}

tbl_pa <- function(d = pa, region_order = c("AK", "PA", "GA")) {
  ks <- c(COMP_SP, "primprod")
  d <- d |> mutate(region_key = factor(region_key, region_order)) |> arrange(region_key, desc(composite))
  show <- d |> transmute(Area = name, !!!setNames(lapply(ks, \(k) d[[k]]), ks),
                         composite = glue("{fmt(composite)} ({rank_nat})"), composite_usa = glue("{fmt(composite_usa)} ({rank_usa})"),
                         composite_eco = glue("{fmt(composite_eco)} ({rank_eco})"))
  for (k in ks) show[[k]] <- ifelse(is.na(d[[k]]), "n/r", ifelse(d[[k]] < 10, f1(d[[k]]), fmt(d[[k]])))
  ft <- flextable(show) |>
    set_header_labels(composite = "Composite (rank)", composite_usa = "US denominator (rank)", composite_eco = "Within ecoregion (rank)") |>
    flextable::compose(part = "header", j = ks, value = as_paragraph(as_image(src = unname(icon_png[ks]), width = 0.22, height = 0.22), "\n",
                                                          as_chunk(unname(comps$short[match(ks, comps$key)])))) |>
    ft_base(7) |> flextable::width(j = seq_len(ncol(show)), width = c(1.15, rep(0.47, length(ks)), 0.62, 0.62, 0.62)) |>
    flextable::align(j = 2:ncol(show), align = "center", part = "all")
  for (k in c(ks, "composite")) {
    ft <- bg(ft, j = k, bg = lq_hex(d[[k]]), part = "body")
    dark <- which(!is.na(d[[k]]) & (d[[k]] < 12 | d[[k]] > 900))
    if (length(dark)) ft <- flextable::color(ft, i = dark, j = k, color = "white", part = "body")
  }
  ft <- bold(ft, j = "composite", part = "body")
  brk <- which(diff(as.integer(d$region_key)) != 0)
  if (length(brk)) ft <- hline(ft, i = brk, border = fp_border(color = "grey50", width = 0.5))
  ft
}

TABLE_SLOTS$coverage <- \() tbl_coverage()
TABLE_SLOTS$pa       <- \() tbl_pa()
