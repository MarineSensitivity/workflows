#!/usr/bin/env Rscript
# figures of scripts/og/patches/README.md: what each group of msens patches to OBIS's pipeline makes visible.
#   Rscript scripts/og/patches_figures.R            # from the workflows root; writes scripts/og/patches/img/*.png
#   Rscript scripts/og/patches_figures.R 2 4        # only figures 2 and 4
# inputs
#   data/og/cv_metrics.csv, data/og/timings.csv     committed (written by cv_metrics.R, timings.R)
#   OG_OUT  (default ~/_big/sdm/og)                 our run folders: prediction COGs, held-out fold predictions, progress marks
#   OG_OBIS (default ~/_big/sdm/obis/species)       OBIS's published models; when the folder is absent they are read from
#                                                   the public bucket (s3://obis-maps, anonymous https), so figures 1 and 6
#                                                   need the network on a machine without the local copy
# colours: three categorical hues that pass the all-pairs colour-vision checks (blue, orange, aqua) plus greys; one-hue
# blue ramp for suitability; blue <-> red around a grey midpoint for differences. text is never in a series colour.
librarian::shelf(arrow, dplyr, ggplot2, patchwork, purrr, readr, scales, terra, tidyr, quiet = TRUE)

home    <- path.expand("~")
dir_og  <- Sys.getenv("OG_OUT",  file.path(home, "_big/sdm/og"))
dir_ob  <- Sys.getenv("OG_OBIS", file.path(home, "_big/sdm/obis/species"))
dir_img <- "scripts/og/patches/img"
url_ob  <- "https://obis-maps.s3.amazonaws.com/sdm/species"
stopifnot(
  "run from the workflows root" = file.exists("data/og/cv_metrics.csv"),
  "og run folders not found"    = dir.exists(dir_og))
dir.create(dir_img, showWarnings = FALSE, recursive = TRUE)
which_figs <- as.integer(commandArgs(trailingOnly = TRUE))
if (!length(which_figs)) which_figs <- 1:6

# palette ----
C_BLUE   <- "#257de0"
C_ORANGE <- "#f47230"
C_AQUA   <- "#00b894"
C_RED    <- "#ec4647"
C_TEXT   <- "#191919"
C_TEXT2  <- "#666666"
C_GRID   <- "#e6e6e6"
C_LAND   <- "#d4d4d4"
C_MUTE   <- "#b3b3b3"
RAMP_BLUE <- c("#cce3fd", "#84b9f3", "#338ced", "#1b64be", "#0e3d7e")

theme_og <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      text               = element_text(colour = C_TEXT),
      axis.text          = element_text(colour = C_TEXT2),
      axis.title         = element_text(colour = C_TEXT2, size = rel(0.9)),
      plot.title         = element_text(face = "bold", size = rel(1.1)),
      plot.subtitle      = element_text(colour = C_TEXT2, size = rel(0.9), lineheight = 1.15),
      plot.caption       = element_text(colour = C_TEXT2, size = rel(0.8), hjust = 0, lineheight = 1.15),
      plot.title.position = "plot", plot.caption.position = "plot",
      strip.text         = element_text(colour = C_TEXT, face = "bold", hjust = 0, lineheight = 1.15),
      panel.grid.minor   = element_blank(),
      panel.grid.major   = element_line(colour = C_GRID, linewidth = 0.3),
      legend.position    = "top", legend.justification = "left",
      legend.title       = element_text(colour = C_TEXT2, size = rel(0.85)),
      legend.text        = element_text(colour = C_TEXT, size = rel(0.85)),
      plot.background    = element_rect(fill = "white", colour = NA))
}
save_fig <- function(p, name, w, h) {
  f <- file.path(dir_img, name)
  ggsave(f, p, width = w, height = h, dpi = 150, device = ragg::agg_png, bg = "white")
  cat(sprintf("%-34s %4.0f KB\n", name, file.size(f) / 1024))
}
SPECIES <- c(
  loggerhead = "loggerhead", green = "green turtle", hawksbill = "hawksbill", kemps_ridley = "Kemp's ridley",
  leatherback = "leatherback", olive_ridley = "olive ridley", right_whale = "N. Atlantic right whale")
hm <- function(mins) ifelse(mins >= 60, sprintf("%d h %02d", mins %/% 60, round(mins %% 60)), sprintf("%d min", round(mins)))

# paths of a run's files ----
f_pred <- function(id, acro, method = "ensemble") {
  rel <- sprintf("taxonid=%s/model=%s/predictions/taxonid=%s_model=%s_method=%s_scen=current_cog.tif", id, acro, id, acro, method)
  if (acro != "mpaeu") return(file.path(dir_og, rel))
  if (file.exists(file.path(dir_ob, rel))) file.path(dir_ob, rel) else paste0("/vsicurl/", url_ob, "/", rel)
}
f_metric <- function(id, acro, tail) {
  rel <- sprintf("taxonid=%s/model=%s/metrics/taxonid=%s_model=%s_%s", id, acro, id, acro, tail)
  if (acro != "mpaeu") return(file.path(dir_og, rel))
  if (file.exists(file.path(dir_ob, rel))) file.path(dir_ob, rel) else paste0(url_ob, "/", rel)
}
p10_of <- function(id, acro) {
  d <- as.data.frame(read_parquet(f_metric(id, acro, "what=thresholds.parquet")))
  100 * d$p10[d$model == "ensemble"]
}
land <- function() geom_polygon(data = map_data("world"), aes(long, lat, group = group), fill = C_LAND, colour = NA,
                                inherit.aes = FALSE)
map_theme <- function() theme_og() + theme(
  axis.title = element_blank(), axis.text = element_blank(), panel.grid = element_blank(),
  legend.key.width = unit(1.4, "cm"), legend.key.height = unit(0.25, "cm"))

# 1. control: the published leatherback model and our pinned re-run ----
fig_control <- function() {
  id  <- 137209
  r_p <- rast(f_pred(id, "mpaeu"))[[1]]
  r_o <- rast(f_pred(id, "ogp"))[[1]]
  stopifnot("the two rasters are not on the same grid" = compareGeom(r_p, r_o, stopOnError = FALSE))
  v   <- cbind(pub = values(r_p)[, 1], ours = values(r_o)[, 1])
  ok  <- complete.cases(v)
  r   <- cor(v[ok, 1], v[ok, 2])
  n   <- sum(ok)
  cat(sprintf("leatherback ogp vs published: r = %.4f over %s cells\n", r, comma(n)))
  # counts of every (published, ours) pair of 0-100 values
  cnt <- tabulate(v[ok, 1] * 101 + v[ok, 2] + 1, nbins = 101 * 101)
  d_c <- tibble(pub = rep(0:100, each = 101), ours = rep(0:100, times = 101), n = cnt) |> filter(n > 0)
  rm(v); gc(verbose = FALSE)

  agg  <- function(x) as.data.frame(aggregate(x, fact = 10, fun = "mean", na.rm = TRUE), xy = TRUE) |> setNames(c("x", "y", "v"))
  d_p  <- agg(r_p); d_o <- agg(r_o); d_d <- agg(r_o - r_p)
  m_suit <- function(d, title) ggplot(d) + land() +
    geom_raster(aes(x, y, fill = v)) +
    scale_fill_gradientn(colours = RAMP_BLUE, limits = c(0, 100), name = "suitability (0 to 100)") +
    coord_equal(expand = FALSE, xlim = c(-180, 180), ylim = c(-75, 85)) +
    labs(title = title) + map_theme() + theme(plot.title = element_text(face = "plain", size = rel(0.95)))
  p_p <- m_suit(d_p, sprintf("OBIS published (P10 threshold %.0f)", p10_of(id, "mpaeu")))
  p_o <- m_suit(d_o, sprintf("Our re-run, pinned to the published fit points and predictors (P10 %.0f)", p10_of(id, "ogp")))
  p_d <- ggplot(d_d) + land() +
    geom_raster(aes(x, y, fill = v)) +
    scale_fill_gradient2(low = C_BLUE, mid = "#f5f5f5", high = C_RED, midpoint = 0, limits = c(-40, 40), oob = squish,
                         name = "ours minus published") +
    coord_equal(expand = FALSE, xlim = c(-180, 180), ylim = c(-75, 85)) +
    labs(title = "Difference") + map_theme() + theme(plot.title = element_text(face = "plain", size = rel(0.95)))
  p_c <- ggplot(d_c, aes(pub, ours, fill = n)) +
    geom_raster() +
    geom_abline(slope = 1, intercept = 0, colour = C_TEXT2, linewidth = 0.3) +
    scale_fill_gradientn(colours = RAMP_BLUE, trans = "log10", labels = label_comma(), name = "cells") +
    coord_equal(expand = FALSE, xlim = c(0, 100), ylim = c(0, 100)) +
    labs(title = sprintf("Cell by cell: r = %.3f over %s million cells", r, format(round(n / 1e6, 1), nsmall = 1)),
         x = "published suitability", y = "our suitability") +
    theme_og() + theme(plot.title = element_text(face = "plain", size = rel(0.95)), legend.key.width = unit(1.2, "cm"),
                       legend.key.height = unit(0.25, "cm"))
  p <- (p_p + p_o) / (p_d + p_c) +
    plot_annotation(
      title    = "Leatherback turtle: the patched pipeline on our machine gives back the published model",
      subtitle = "Ensemble of Maxent, random forest and XGBoost, current conditions, 0.05 degree cells averaged to 0.5 degree for the maps.",
      caption  = paste0(
        "Run ogp (OG_HYP_FROM + OG_FITOCC_FROM: predictor set and 7,600 fit points taken from the published run; tuning and folds are our own, ",
        "seed 137209).\nPublished: s3://obis-maps/sdm/species/taxonid=137209/model=mpaeu. Figure: scripts/og/patches_figures.R."),
      theme = theme_og())
  save_fig(p, "01_control_leatherback.png", 12, 8.2)
}

# 2. background: what the gate reads and what the held-back records say ----
fig_background <- function() {
  runs <- c(
    mpaeu = "OBIS published (random background)",
    ogc   = "ours, random background",
    ogm   = "ours, target group: all air-breathing megafauna",
    og    = "ours, target group: the species' own order")
  d <- read_csv("data/og/cv_metrics.csv", show_col_types = FALSE) |>
    filter(method == "ensemble", acro %in% names(runs)) |>
    transmute(
      species = factor(SPECIES[common], levels = rev(SPECIES)),
      run     = factor(runs[acro], levels = runs),
      measure = if_else(origin == "cv", "cv", "eval"),
      v       = if_else(origin == "cv", cbi, auc)) |>
    mutate(measure = factor(measure, levels = c("cv", "eval"), labels = c(
      "What the acceptance gate reads\ncross-validation Boyce index (kept at 0.3 or more)",
      "What the held-back records say\nAUC on the independent evaluation records (0.5 = chance)")))
  ref <- tibble(measure = factor(levels(d$measure), levels = levels(d$measure)), x = c(0.3, 0.5))
  # the four runs sit on four lanes inside a species row, so near-equal values do not hide each other
  d   <- d |> mutate(y = as.integer(species) + (2.5 - as.integer(run)) * 0.17)
  lab <- d |> filter(species == "loggerhead", run == runs[["og"]], grepl("held-back", measure)) |>
    mutate(label = sprintf("%.2f: worse than chance, and the gate kept it", v))
  p <- ggplot(d, aes(v, y)) +
    geom_vline(data = ref, aes(xintercept = x), colour = C_TEXT2, linewidth = 0.4) +
    geom_hline(yintercept = seq(1.5, length(SPECIES) - 0.5, 1), colour = C_GRID, linewidth = 0.3) +
    geom_point(aes(fill = run, shape = run), size = 3.2, colour = "white", stroke = 0.8) +
    geom_text(data = lab, aes(x = 0.515, label = label), hjust = 0, size = 3.1, colour = C_TEXT) +
    facet_wrap(~measure, scales = "free_x") +
    scale_y_continuous(breaks = seq_along(SPECIES), labels = rev(SPECIES), expand = expansion(add = 0.15)) +
    scale_fill_manual(values = setNames(c(C_TEXT2, C_AQUA, C_BLUE, C_ORANGE), runs), name = NULL) +
    scale_shape_manual(values = setNames(c(23, 22, 21, 24), runs), name = NULL) +
    scale_x_continuous(expand = expansion(mult = 0.08)) +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE), shape = guide_legend(nrow = 2, byrow = TRUE)) +
    labs(
      title    = "A target-group background can ruin a model, and the cross-validation gate does not see it",
      subtitle = "Ensemble models of seven species, fitted four ways. The background option (OG_BG_FROM) is the only thing that differs between the three runs of ours.",
      x = NULL, y = NULL,
      caption = paste0(
        "Evaluation sets hold 11 to 24 records, so one value is noisy; the pattern across species is the result. Random-background run of ours: leatherback ",
        "and right whale only.\nSource: data/og/cv_metrics.csv (scripts/og/cv_metrics.R). Figure: scripts/og/patches_figures.R.")) +
    theme_og() + theme(panel.grid.major.y = element_blank(), panel.spacing.x = unit(1.4, "lines"),
                       axis.text.y = element_text(colour = C_TEXT))
  save_fig(p, "02_background_gate_vs_eval.png", 11, 6)
}

# 3. held-out fold predictions: where the model misses presences it has not seen ----
fig_heldout <- function() {
  id <- 137209; acro <- "ogp"
  methods <- c("maxent", "rf_classification_ds", "xgboost")
  rd <- function(what) map_dfr(methods, \(m) read_parquet(f_metric(id, acro, sprintf("method=%s_what=%s.parquet", m, what))))
  # the ensemble of a row is the median of the three algorithms (as on the map, and as obis_range_constraint.qmd does):
  # held-out (test) and in-fold (train) predictions
  te <- rd("cvpred")      |> summarise(pred = median(pred), .by = c(fold, idx, presence, lon, lat))
  tr <- rd("cvpredtrain") |> summarise(pred = median(pred), .by = c(fold, idx, presence))
  # per fold: the threshold that keeps 90 % of the presences the fold-model was trained on, applied to the block it never saw
  thr <- tr |> filter(presence == 1) |> summarise(thr = quantile(pred, 0.1, names = FALSE), .by = fold)
  te  <- te |> left_join(thr, by = "fold") |> mutate(kept = pred >= thr)
  s <- te |> filter(presence == 1) |> summarise(n = n(), heldout = mean(kept), .by = fold) |> arrange(fold) |>
    left_join(tr |> filter(presence == 1) |> left_join(thr, by = "fold") |> summarise(infold = mean(pred >= thr), .by = fold), by = "fold")
  print(as.data.frame(s |> mutate(across(c(heldout, infold), ~ round(.x, 3)))))
  all_ho <- with(te |> filter(presence == 1), mean(kept))

  d_pts <- te |> filter(presence == 1) |>
    mutate(status = factor(if_else(kept, "kept", "missed"), levels = c("kept", "missed"))) |> arrange(status)
  p_map <- ggplot(d_pts) + land() +
    geom_point(aes(lon, lat, colour = status), size = 0.55, alpha = 0.85) +
    scale_colour_manual(values = c(kept = C_BLUE, missed = C_ORANGE), name = "held-out presence",
                        labels = c("kept: at or above its fold's threshold", "missed: below it")) +
    guides(colour = guide_legend(override.aes = list(size = 3, alpha = 1))) +
    coord_equal(expand = FALSE, xlim = c(-180, 180), ylim = c(-62, 78)) +
    labs(title = "Where: each fit point, predicted by the model that never saw its block") +
    map_theme() + theme(plot.title = element_text(face = "plain", size = rel(0.95)))
  d_bar <- s |> transmute(fold = factor(fold), `on the blocks it was trained on` = infold, `on the block it never saw` = heldout) |>
    pivot_longer(-fold, names_to = "set", values_to = "sens") |>
    mutate(set = factor(set, levels = c("on the blocks it was trained on", "on the block it never saw")))
  p_bar <- ggplot(d_bar, aes(fold, sens, fill = set)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.62) +
    geom_text(aes(label = percent(sens, accuracy = 1)), position = position_dodge(width = 0.72), vjust = -0.5, size = 3,
              colour = C_TEXT) +
    scale_fill_manual(values = c(C_MUTE, C_BLUE), name = "share of presences kept") +
    scale_y_continuous(labels = label_percent(), limits = c(0, 1.08), breaks = c(0, 0.25, 0.5, 0.75, 1), expand = c(0, 0)) +
    guides(fill = guide_legend(nrow = 2)) +
    labs(title = "How many: the same threshold, in sample and out", x = "spatial cross-validation fold", y = NULL) +
    theme_og() + theme(panel.grid.major.x = element_blank(), plot.title = element_text(face = "plain", size = rel(0.95)))
  p <- p_map + p_bar + plot_layout(widths = c(2.1, 1)) +
    plot_annotation(
      title    = sprintf("Leatherback turtle: a threshold that keeps 90 %% of the fit points keeps %.0f %% of presences in blocks the model has not seen",
                         100 * all_ho),
      subtitle = "From the saved fold predictions (cvpred, cvpredtrain): median of Maxent, random forest and XGBoost for each of the 7,600 fit points, no refitting.",
      caption  = paste0(
        "Per fold, the threshold is the 10th percentile of the fold-model's predictions at its own training presences (P10), then applied to the held-out block.\n",
        "Run ogp, files taxonid=137209_model=ogp_method=*_what=cvpred.parquet and _what=cvpredtrain.parquet. Figure: scripts/og/patches_figures.R."),
      theme = theme_og())
  save_fig(p, "03_heldout_fold_predictions.png", 12, 5)
}

# 4. progress marks: where the hours of a fit go ----
fig_progress <- function() {
  runs <- tribble(
    ~id,    ~acro,  ~label,
    137205, "ogm",  "loggerhead\nour thinning",
    137209, "ogm",  "leatherback\nour thinning",
    137206, "ogm",  "green turtle\nour thinning",
    137205, "ogmp", "loggerhead\nOBIS's published fit points")
  n_fit <- read_csv("data/og/cv_metrics.csv", show_col_types = FALSE) |> distinct(taxon, acro, n_fit)
  one <- function(id, acro, label) {
    f <- file.path(dir_og, sprintf("taxonid=%s/model=%s/taxonid=%s_model=%s_what=progress.tsv", id, acro, id, acro))
    d <- read_tsv(f, show_col_types = FALSE, col_types = cols(time = col_datetime(), .default = col_character())) |>
      mutate(mins = as.numeric(difftime(time, lag(time, default = first(time)), units = "mins")),
             part = case_when(
               what == "Fit maxent"  & note == "done" ~ "Maxent",
               what == "Fit rf"      & note == "done" ~ "random forest",
               what == "Fit xgboost" & note == "done" ~ "XGBoost",
               row_number() <= which(what == "Fit maxent" & note == "start")[1] ~ "before the fit",
               TRUE ~ "after the fit"))
    d |> summarise(mins = sum(mins), .by = part) |> mutate(id = id, acro = acro, label = label)
  }
  d <- pmap_dfr(runs, one) |>
    left_join(n_fit, by = c("id" = "taxon", "acro")) |>
    mutate(row = sprintf("%s\n%s fit points", label, comma(n_fit)))
  tot <- d |> summarise(total = sum(mins), maxent = sum(mins[part == "Maxent"]), rf = sum(mins[part == "random forest"]),
                        xgb = sum(mins[part == "XGBoost"]), .by = row) |>
    mutate(txt = sprintf("%s in all\nMaxent %s (%.0f %%), random forest %s, XGBoost %s",
                         hm(total), hm(maxent), 100 * maxent / total, hm(rf), hm(xgb)))
  print(as.data.frame(tot |> mutate(row = gsub("\n", " | ", row))))
  parts <- c("before the fit", "Maxent", "random forest", "XGBoost", "after the fit")
  d <- d |> mutate(part = factor(part, levels = rev(parts)), row = factor(row, levels = rev(unique(row))), h = mins / 60)
  p <- ggplot(d, aes(h, row)) +
    geom_col(aes(fill = part), width = 0.42, colour = "white", linewidth = 0.6) +
    geom_text(data = tot, aes(x = total / 60, label = txt), hjust = 0, nudge_x = 0.25, size = 3.1, colour = C_TEXT,
              lineheight = 1.05) +
    scale_fill_manual(values = c("before the fit" = "#d9d9d9", "Maxent" = C_BLUE, "random forest" = C_AQUA, "XGBoost" = C_ORANGE,
                                 "after the fit" = "#b3b3b3"), breaks = parts, name = NULL) +
    scale_x_continuous(breaks = seq(0, 30, 4), limits = c(0, 31), expand = c(0, 0), labels = \(x) paste0(x, " h")) +
    labs(
      title    = "The progress marks show where a long fit spends its time: almost all of it is Maxent tuning",
      subtitle = "Wall time of one species' model fit from its _what=progress.tsv, megafauna target-group background, 2 to 6 cores on a Mac mini.",
      x = NULL, y = NULL,
      caption  = paste0(
        "Before the fit: loading, thinning, data preparation, bias assessment, predictor selection. After: prediction, response curves, variable importance, ",
        "ensemble, masks, post-evaluation.\nWithout the marks the pipeline writes nothing between the bias metrics and the end of the fit. Figure: scripts/og/patches_figures.R.")) +
    theme_og() + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = C_TEXT, lineheight = 1.05))
  save_fig(p, "04_progress_marks.png", 11.5, 4.4)
}

# 5. scenarios: prediction time for thirteen scenarios against the current period alone ----
fig_scenarios <- function() {
  d <- read_csv("data/og/timings.csv", show_col_types = FALSE) |>
    filter(common %in% c("right_whale", "leatherback"), acro %in% c("mpaeu", "ogp")) |>
    mutate(part = case_when(step == "Model fit" ~ "model fit", step == "Model prediction" ~ "prediction", TRUE ~ "everything else")) |>
    summarise(mins = sum(mins), .by = c(common, acro, n_fit, part)) |>
    mutate(
      sp   = factor(sprintf("%s (%s fit points in both runs)", SPECIES[common], comma(n_fit)),
                    levels = sprintf("%s (%s fit points in both runs)", SPECIES[c("right_whale", "leatherback")], comma(c(289, 7600)))),
      run  = factor(if_else(acro == "mpaeu", "OBIS published log\ncurrent + 10 future scenarios", "ours, pinned re-run\ncurrent only"),
                    levels = c("ours, pinned re-run\ncurrent only", "OBIS published log\ncurrent + 10 future scenarios")),
      part = factor(part, levels = rev(c("model fit", "prediction", "everything else"))))
  tot <- d |> summarise(total = sum(mins), pred = sum(mins[part == "prediction"]), .by = c(sp, run)) |>
    mutate(txt = sprintf("%s in all, prediction %s (%.0f %%)", hm(total), hm(pred), 100 * pred / total))
  print(as.data.frame(tot |> mutate(run = gsub("\n", " | ", run))))
  p <- ggplot(d, aes(mins, run)) +
    geom_col(aes(fill = part), width = 0.42, colour = "white", linewidth = 0.6) +
    geom_text(data = tot, aes(x = total, label = paste0("  ", txt)), hjust = 0, size = 3.1, colour = C_TEXT) +
    facet_wrap(~sp, ncol = 1, scales = "free_x") +
    scale_fill_manual(values = c("model fit" = C_BLUE, "prediction" = C_ORANGE, "everything else" = "#c4c4c4"),
                      breaks = c("model fit", "prediction", "everything else"), name = NULL) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.75)), labels = \(x) paste0(x, " min")) +
    labs(
      title    = "For a species with few records, most of a published run is predicting the future scenarios",
      subtitle = "Minutes per step from each run's own log.json. The machines differ, so compare the shares within a bar, not the totals between bars.",
      x = NULL, y = NULL,
      caption  = "OG_SCENARIOS=all restores the full set. Source: data/og/timings.csv (scripts/og/timings.R). Figure: scripts/og/patches_figures.R.") +
    theme_og() + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = C_TEXT, lineheight = 1.05))
  save_fig(p, "05_scenarios_time.png", 11, 4.6)
}

# 6. loggerhead: the same background and tuning, two sets of fit points ----
fig_loggerhead <- function() {
  id <- 137205
  runs <- tribble(
    ~acro,   ~title,
    "mpaeu", "OBIS published: 1,160 fit points, random background, habitat depth layers",
    "ogmp",  "Ours, pinned to those 1,160 fit points: megafauna background, surface layers",
    "ogm",   "Ours, our thinning: 23,666 fit points, megafauna background, surface layers")
  # 110 E to 60 W across the antimeridian: the western half is shifted into 0-360 longitude and joined to the eastern
  one <- function(acro, title) {
    p10 <- p10_of(id, acro)
    r   <- rast(f_pred(id, acro))[[1]]
    r   <- merge(crop(r, ext(110, 180, -10, 68)), shift(crop(r, ext(-180, -60, -10, 68)), dx = 360))
    r   <- aggregate(r >= p10, fact = 5, fun = "mean", na.rm = TRUE)       # share of each 0.25 degree block inside the footprint
    as.data.frame(r, xy = TRUE) |> setNames(c("x", "y", "v")) |> filter(v > 0) |>
      mutate(panel = sprintf("%s (P10 %.0f)", title, p10))
  }
  d <- pmap_dfr(runs, one)
  d$panel <- factor(d$panel, levels = unique(d$panel))
  w <- map_data("world2")
  p <- ggplot(d) +
    geom_polygon(data = w, aes(long, lat, group = group), fill = C_LAND, colour = NA) +
    geom_raster(aes(x, y, fill = v)) +
    facet_wrap(~panel, ncol = 1) +
    scale_fill_gradientn(colours = RAMP_BLUE[2:5], limits = c(0, 1), labels = label_percent(),
                         name = "share of each 0.25 degree block at or above the model's own P10",
                         guide = guide_colourbar(title.position = "top")) +
    scale_x_continuous(breaks = seq(120, 300, 30), labels = \(x) ifelse(x > 180, paste0(360 - x, "°W"), ifelse(x == 180, "180°", paste0(x, "°E")))) +
    coord_equal(expand = FALSE, xlim = c(110, 300), ylim = c(-10, 68)) +
    labs(
      title    = "Loggerhead turtle: the fit points decide the footprint",
      subtitle = "Ensemble footprint at each model's own P10 threshold, North Pacific to the western Atlantic.\nPinning the fit points (OG_FITOCC_FROM) isolates the thinning from everything else.",
      x = NULL, y = NULL,
      caption  = paste0(
        "The middle and bottom maps differ only in the fit points. The top map also differs in background and in depth layers (depth-mean, from mode of life benthic).\n",
        "Published: s3://obis-maps/sdm/species/taxonid=137205/model=mpaeu. Figure: scripts/og/patches_figures.R.")) +
    theme_og() + theme(panel.grid = element_blank(), axis.text.y = element_blank(), legend.key.width = unit(1.6, "cm"),
                       legend.key.height = unit(0.25, "cm"), strip.text = element_text(face = "plain"))
  save_fig(p, "06_loggerhead_fit_points.png", 10, 11.5)
}

figs <- list(fig_control, fig_background, fig_heldout, fig_progress, fig_scenarios, fig_loggerhead)
for (i in which_figs) figs[[i]]()
