# helpers of build_og_points.qmd: the record-level pass over the OBIS and GBIF snapshots (one row per taxon x dataset x
# 0.05-degree cell x year x rule fields), the record rules, and the writer of the per-species point files the OBIS
# pipeline (iobis/mpaeu_sdm) reads. needs: glue, dplyr, tibble (loaded by the notebook) and libs/occ_qc.R (the
# snapshot locations, the dataset method classes).

OGP_NC  <- 7200L   # the pipeline's 0.05-degree grid (-180..180, 90..-90), the same as global05
OGP_NR  <- 3600L
OGP_RES <- 0.05

#' the record-level DNA evidence of an OBIS record, as SQL on the interpreted struct `i` (as in oq_obis_year_sql)
ogp_rec_dna_sql <- "(regexp_matches(lower(coalesce(left(i.organismQuantityType, 40), '')), 'read|sequenc|asv|otu|amplicon|dna|copies')
              OR regexp_matches(lower(coalesce(i.identificationRemarks, '') || ' ' || coalesce(i.identificationReferences, '')), 'blast|dada2|asv|otu|metabarcod|barcod|sequenc|rdp|qiime|primer|pcr|genbank|bold|percent identity|confidence')
              OR (i.associatedSequences IS NOT NULL AND upper(regexp_replace(i.basisOfRecord, '[^A-Za-z]', '', 'g')) = 'MATERIALSAMPLE'))"

#' SQL of the OBIS point scan: every record of the listed species with coordinates, counted per dataset, 0.05-degree
#' cell (ix from the west, iy from the south), year and the fields the record rules read
ogp_obis_scan_sql <- function(files, f_sp, f_out) glue("
  COPY (
    WITH r AS (
      SELECT o.dataset_id, o.interpreted AS i, o.absence, o.dropped
      FROM read_parquet({files}, union_by_name = true) o
      WHERE o.interpreted.speciesid IN (SELECT aphia FROM '{f_sp}') AND o.interpreted.decimalLongitude IS NOT NULL)
    SELECT i.speciesid::INTEGER AS aphia, dataset_id AS dataset,
           least(greatest(floor((i.decimalLongitude + 180) * 20)::INTEGER, 0), 7199) AS ix,
           least(greatest(floor((i.decimalLatitude  +  90) * 20)::INTEGER, 0), 3599) AS iy,
           i.date_year::INTEGER AS yr,
           upper(regexp_replace(i.basisOfRecord, '[^A-Za-z]', '', 'g')) AS bor,
           coalesce(absence, false) AS absence, coalesce(dropped, false) AS dropped,
           {ogp_rec_dna_sql} AS rec_dna,
           regexp_matches(lower(coalesce(i.occurrenceRemarks, '') || ' ' || coalesce(i.eventRemarks, '') || ' ' || coalesce(i.fieldNotes, '') || ' ' || coalesce(i.locality, '')), 'captiv|aquarium|zoo |cultur|rehab|market|released|hatchery|purchased|laborator') AS rem_captive,
           coalesce(i.coordinateUncertaintyInMeters >= 100000, false) AS unc_ge100km,
           (i.decimalLatitude = 0 AND i.decimalLongitude = 0) AS xy_zero,
           count(*) AS n, count(DISTINCT i.eventDate) AS n_date
    FROM r GROUP BY ALL
  ) TO '{f_out}' (FORMAT parquet)")

#' SQL of the GBIF point scan (the snapshot has no AphiaID: `f_sp` lists every name a species goes by)
ogp_gbif_scan_sql <- function(files, f_sp, f_out) glue("
  COPY (
    SELECT u.aphia, g.datasetkey AS dataset,
           least(greatest(floor((g.decimallongitude + 180) * 20)::INTEGER, 0), 7199) AS ix,
           least(greatest(floor((g.decimallatitude  +  90) * 20)::INTEGER, 0), 3599) AS iy,
           g.\"year\"::INTEGER AS yr,
           upper(regexp_replace(g.basisofrecord, '[^A-Za-z]', '', 'g')) AS bor,
           coalesce(g.occurrencestatus = 'NOT_DETECTED' OR coalesce(g.individualcount, 1) = 0, false) AS absence, false AS dropped,
           false AS rec_dna, false AS rem_captive,
           coalesce(g.coordinateuncertaintyinmeters >= 100000, false) AS unc_ge100km,
           list_contains(coalesce(g.issue, []::VARCHAR[]), 'ZERO_COORDINATE') OR (g.decimallatitude = 0 AND g.decimallongitude = 0) AS xy_zero,
           count(*) AS n, count(DISTINCT g.eventdate) AS n_date
    FROM read_parquet({files}) g JOIN '{f_sp}' u ON g.species = u.species WHERE g.decimallongitude IS NOT NULL
    GROUP BY ALL
  ) TO '{f_out}' (FORMAT parquet)")

# datasets ----
#' the dataset table the record rules read: method class and DNA flag per source dataset, from the description caches
#' of explore_occurrence_qc.qmd (obis_datasets, gbif_datasets, gbif_dna_datasets), classed by oq_classify()
ogp_datasets <- function(dir_qc) {
  stopifnot("dataset caches of explore_occurrence_qc.qmd not found (render it first)" =
              all(file.exists(file.path(dir_qc, c("obis_datasets.parquet", "gbif_datasets.parquet", "gbif_dna_datasets.parquet")))))
  rd <- \(f) arrow::read_parquet(file.path(dir_qc, f)) |> tibble::as_tibble()
  dplyr::bind_rows(
    # a dataset is DNA-derived as a whole when at least half of its occurrences carry the extension
    rd("obis_datasets.parquet") |> dplyr::mutate(src = "obis", dna_ds = dna_ext & n_dna_ext >= 0.5 * pmax(n_occ, 1)) |> oq_classify(),
    rd("gbif_datasets.parquet") |> dplyr::left_join(rd("gbif_dna_datasets.parquet"), by = "dataset") |>
      dplyr::mutate(src = "gbif", dna_ds = dplyr::coalesce(n_sequenced, 0) + dplyr::coalesce(n_dna_ext, 0) > 0) |> oq_classify()) |>
    dplyr::select(src, dataset, title, method, dna_ds)
}

# record rules ----
#' the record rules, in order: a record is counted under the first one that removes it. `sql` is a condition on the
#' scan row `p` joined to its dataset `d` (method, dna_ds) and its verdict `v` (flagged); min_year is glued in.
ogp_rules <- function(min_year = 1950) tibble::tribble(
  ~rule,     ~label,                                                        ~sql,
  "absence", "absence records (set aside as absences)",                     "p.absence",
  "dropped", "dropped by OBIS quality control",                             "p.dropped",
  "fossil",  "fossil and living (captive) specimens",                       "p.bor IN ('FOSSILSPECIMEN', 'LIVINGSPECIMEN')",
  "edna",    "DNA-derived records",                                         "(p.src = 'obis' AND (coalesce(d.dna_ds, FALSE) OR p.rec_dna)) OR (p.src = 'gbif' AND coalesce(d.dna_ds, FALSE) AND p.bor = 'MATERIALSAMPLE' AND coalesce(d.method, '') <> 'barcode_seq') OR coalesce(d.method, '') = 'edna'",
  "dataset", "flagged datasets",                                            "v.dataset IS NOT NULL",
  "coords",  "zero coordinates or uncertainty >= 100 km",                   "p.xy_zero OR p.unc_ge100km",
  "captive", "remarks say captive, cultured, market or released",           "p.rem_captive",
  "year",    paste0("before ", min_year, " or no year"),                    paste0("p.yr IS NULL OR p.yr < ", min_year))

#' CASE expression naming the first rule a scan row falls under ('keep' when none)
ogp_rule_sql <- function(min_year = 1950) {
  r <- ogp_rules(min_year)
  paste0("CASE ", paste(glue("WHEN {r$sql} THEN '{r$rule}'"), collapse = " "), " ELSE 'keep' END")
}

#' what the OBIS pipeline keeps as a presence (obissdm::mp_standardize): every record from 1950 on that is not a
#' fossil or living specimen. absence records are NOT excluded there (they are read into the same table and only
#' written out as absence_points where no kept record shares their cell), and OBIS's export holds no dropped record.
OGP_DEFAULT_SQL <- "NOT p.dropped AND coalesce(p.bor, '') NOT IN ('FOSSILSPECIMEN', 'LIVINGSPECIMEN') AND p.yr >= 1950"

# fitting and map areas ----
#' SQL of the tier table (see explore_range_evidence.qmd, 'Proposed rule'): one row per taxon x piece with its tier.
#' `rec` = (aphia, piece, n: record cells), `lists` = (aphia, piece, f, w, us_poly, iucn), `adj` = (a, b) touching
#' pieces. expert = 'all' (IUCN range or US polygon), 'us_poly' (the IUCN range held out, for tests against it) or
#' 'none'. background = expert + records; mask = background + adjacent.
ogp_tier_sql <- function(rec, lists, adj, min_share = 0.033, expert = c("all", "us_poly", "none")) {
  expert  <- match.arg(expert)
  exp_sql <- c(all = "(iucn OR us_poly)", us_poly = "us_poly", none = "FALSE")[[expert]]
  glue("
  WITH k AS (SELECT aphia, piece FROM {rec} UNION SELECT aphia, piece FROM {lists}),
  e AS (SELECT k.aphia, k.piece, coalesce(r.n, 0)::DOUBLE AS occ_n, coalesce(l.f, FALSE) AS f, coalesce(l.w, FALSE) AS w,
               coalesce(l.us_poly, FALSE) AS us_poly, coalesce(l.iucn, FALSE) AS iucn
        FROM k LEFT JOIN {rec} r USING (aphia, piece) LEFT JOIN {lists} l USING (aphia, piece)),
  a AS (SELECT *, occ_n > 0 AS occ, coalesce(occ_n / nullif(sum(occ_n) OVER (PARTITION BY aphia), 0), 0) AS occ_sh,
               CASE WHEN bool_or(f) OVER (PARTITION BY aphia) THEN f ELSE w END AS listed, {exp_sql} AS expert FROM e),
  b AS (SELECT *, (occ AND (listed OR occ_sh >= {min_share})) AS ok0 FROM a),
  c AS (SELECT * EXCLUDE (ok0), (ok0 OR (occ AND NOT bool_or(ok0) OVER (PARTITION BY aphia))) AS occ_ok FROM b),
  x AS (SELECT DISTINCT c.aphia, j.b AS piece FROM c JOIN {adj} j ON j.a = c.piece WHERE c.expert OR c.occ_ok),
  t AS (SELECT c.aphia, c.piece,
               CASE WHEN c.expert THEN 'expert' WHEN c.occ_ok THEN 'records' WHEN x.aphia IS NOT NULL AND (c.listed OR c.occ) THEN 'adjacent'
                    WHEN c.occ THEN 'stray_record' ELSE 'list_only' END AS tier,
               c.occ AS r, round(c.occ_sh, 4) AS record_share, c.f, c.w, c.us_poly, c.iucn
        FROM c LEFT JOIN x USING (aphia, piece))
  SELECT *, tier IN ('expert', 'records') AS background, tier IN ('expert', 'records', 'adjacent') AS mask FROM t")
}

#' SQL of the piece adjacency: 8-neighbour 0.5-degree cells, wrapped at the antimeridian, at least 5 cell contacts
ogp_adj_sql <- function(grid05 = "grid05") glue("
  WITH g AS (SELECT (idx - 1) // 720 AS r, (idx - 1) % 720 AS c, piece FROM {grid05} WHERE piece IS NOT NULL),
  -- the neighbours are materialised first so the second scan of the grid is a hash join (a single FROM list planned a cross product)
  nb AS (SELECT a.piece, a.r + dr.dr AS r, (a.c + dc.dc + 720) % 720 AS c
         FROM g a, (VALUES (-1), (0), (1)) dr(dr), (VALUES (-1), (0), (1)) dc(dc))
  SELECT nb.piece AS a, b.piece AS b, count(*) AS n
  FROM nb JOIN g b ON b.r = nb.r AND b.c = nb.c WHERE nb.piece <> b.piece
  GROUP BY 1, 2 HAVING count(*) >= 5")

# cells ----
#' move cells that are NA on the pipeline's base layer to a valid neighbour, as mp_standardize does (queen's case, one
#' cell; a cell with no valid neighbour is dropped). `ix`, `iy` index the 0.05-degree grid from the west and the south.
#' returns a tibble (ix, iy, ix2, iy2) with NA where the cell is dropped. the neighbour is drawn with a fixed seed.
ogp_snap_land <- function(ix, iy, base, seed = 2023L) {
  stopifnot(terra::ncol(base) == OGP_NC, terra::nrow(base) == OGP_NR)
  cell <- (OGP_NR - 1L - iy) * OGP_NC + ix + 1L
  ok   <- !is.na(base[cell][[1]])
  out  <- tibble::tibble(ix = ix, iy = iy, cell2 = ifelse(ok, cell, NA_integer_))
  if (any(!ok)) {
    adj <- terra::adjacent(base, cell[!ok], directions = "queen")          # one row per cell, 8 neighbours (NA off the grid)
    # a neighbour off the grid is NA: terra drops NA ids when indexing, so look the valid ids up and put them back
    val <- matrix(FALSE, nrow = nrow(adj), ncol = ncol(adj))
    on  <- !is.na(adj)
    val[on] <- !is.na(base[adj[on]][[1]])
    set.seed(seed)
    pick <- max.col(val * matrix(stats::runif(length(val), 0.5, 1), nrow = nrow(val)), ties.method = "first")
    out$cell2[!ok] <- ifelse(rowSums(val) > 0, adj[cbind(seq_len(nrow(adj)), pick)], NA_integer_)
  }
  out |> dplyr::mutate(ix2 = as.integer((cell2 - 1L) %% OGP_NC), iy2 = as.integer(OGP_NR - 1L - (cell2 - 1L) %/% OGP_NC)) |> dplyr::select(-cell2)
}

#' SQL of the per-species point table of one arm, in the pipeline's layout: fit_points, and eval_points when one
#' dataset can be held out as obissdm::mp_standardize holds it out (datasets with more than 10 cells; the more spread
#' half of them; the one with the least share of the species' cells, if that share is at most 10 %).
#' `cells` = (aphia, uid: source dataset, ix, iy: valid 0.05-degree cells, yr_min, yr_max)
ogp_points_sql <- function(cells, max_impact = 10) glue("
  WITH c AS (SELECT * FROM {cells}),
  tot AS (SELECT aphia, count(DISTINCT (ix, iy)) AS n_tot FROM c GROUP BY 1),
  dsx AS (SELECT aphia, uid, count(*) AS n_recs,
                 sqrt(var_pop(-180 + (ix + 0.5) * {OGP_RES}) + var_pop(-90 + (iy + 0.5) * {OGP_RES})) AS spread
          FROM (SELECT DISTINCT aphia, uid, ix, iy FROM c) GROUP BY 1, 2),
  cand AS (SELECT d.*, 100.0 * d.n_recs / t.n_tot AS impact,
                  row_number() OVER (PARTITION BY d.aphia ORDER BY d.spread DESC, d.uid) AS rk, count(*) OVER (PARTITION BY d.aphia) AS n_cand
           FROM dsx d JOIN tot t USING (aphia) WHERE d.n_recs > 10 AND d.spread IS NOT NULL),
  sel AS (SELECT aphia, arg_min(uid, (impact, uid)) AS uid, min(impact) AS impact FROM cand WHERE n_cand > 1 AND rk <= ceil(n_cand * 0.5) GROUP BY 1
          HAVING min(impact) <= {max_impact}),
  yr AS (SELECT aphia, ix, iy, min(yr_min) AS min_year, max(yr_max) AS max_year FROM c GROUP BY 1, 2, 3),
  f AS (SELECT DISTINCT c.aphia, c.ix, c.iy, 'fit_points' AS data_type, NULL::VARCHAR AS dataset_sel
        FROM c LEFT JOIN sel s USING (aphia) WHERE s.uid IS NULL OR c.uid <> s.uid
        UNION ALL
        SELECT DISTINCT c.aphia, c.ix, c.iy, 'eval_points', s.uid FROM c JOIN sel s USING (aphia, uid))
  SELECT f.aphia, -180 + (f.ix + 0.5) * {OGP_RES} AS decimalLongitude, -90 + (f.iy + 0.5) * {OGP_RES} AS decimalLatitude,
         f.data_type, f.dataset_sel, yr.min_year, yr.max_year
  FROM f JOIN yr USING (aphia, ix, iy)")

#' write one key=<AphiaID>.parquet per species into `dir_out` in the schema the pipeline reads; returns the file count
ogp_write_species <- function(d, dir_out, clear = TRUE) {
  stopifnot(all(c("aphia", "species", "decimalLongitude", "decimalLatitude", "data_type", "dataset_sel", "min_year", "max_year") %in% names(d)))
  fs::dir_create(dir_out)
  if (clear) fs::file_delete(fs::dir_ls(dir_out, glob = "*.parquet"))
  sch <- arrow::schema(decimalLongitude = arrow::float64(), decimalLatitude = arrow::float64(), data_type = arrow::utf8(), dataset_sel = arrow::utf8(),
                       taxonID = arrow::int32(), species = arrow::utf8(), min_year = arrow::int32(), max_year = arrow::int32(), fao_confirmed = arrow::float64())
  d <- d |> dplyr::transmute(decimalLongitude, decimalLatitude, data_type, dataset_sel = as.character(dataset_sel), taxonID = as.integer(aphia), species,
                             min_year = as.integer(min_year), max_year = as.integer(max_year), fao_confirmed = NA_real_)
  for (g in split(d, d$taxonID))
    arrow::write_parquet(arrow::arrow_table(g, schema = sch), file.path(dir_out, paste0("key=", g$taxonID[1], ".parquet")))
  length(unique(d$taxonID))
}
