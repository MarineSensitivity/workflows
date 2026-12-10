# helpers of explore_occurrence_qc.qmd: the snapshot scans of OBIS and GBIF (one row per taxon x dataset x 0.5-degree
# cell x method fields), the dataset-description fetches, and the rule table that classes a dataset's method.
# needs: glue, dplyr, purrr, stringr, jsonlite, curl, tibble (loaded by the notebook)

OQ_OBIS_S3 <- "s3://obis-open-data/occurrence"                       # one parquet per dataset, anonymous
OQ_GBIF_S3 <- "s3://gbif-open-data-us-east-1/occurrence"             # monthly snapshots, anonymous
OQ_UA      <- "occurrence-qc-notebook/0.1"                           # generic client name: no contact details leave the machine

#' the 0.5-degree cell index (re_rast05 order: rows from the north) of a longitude / latitude pair, as SQL
oq_idx05_sql <- function(lon, lat) glue(
  "((359 - least(greatest(floor(({lat} + 90) * 2)::INTEGER, 0), 359)) * 720 + least(greatest(floor(({lon} + 180) * 2)::INTEGER, 0), 719) + 1)")

#' SQL of the OBIS scan: presence, absence and dropped records of the listed species, grouped by dataset, cell and
#' every interpreted Darwin Core field that says how the record was made. free text is cut and lower-cased; the long
#' remarks fields are reduced to regex flags. the DNADerivedData / eMoF extensions are NOT read here (reading a list
#' of structs pulls every sequence): the dataset-level extension list of the OBIS API stands in for them.
oq_obis_scan_sql <- function(files, f_sp, f_out) glue("
  COPY (
    WITH r AS (
      SELECT o.dataset_id, o.interpreted AS i, o.absence, o.dropped, o.flags
      FROM read_parquet({files}, union_by_name = true) o
      WHERE o.interpreted.speciesid IN (SELECT aphia FROM '{f_sp}') AND o.interpreted.decimalLongitude IS NOT NULL)
    SELECT i.speciesid::INTEGER AS aphia, dataset_id,
           floor((i.decimalLongitude + 180) * 2)::INTEGER AS ix, floor((i.decimalLatitude + 90) * 2)::INTEGER AS iy,
           i.basisOfRecord AS bor, coalesce(absence, false) AS absence, coalesce(dropped, false) AS dropped,
           list_contains(coalesce(flags, []::VARCHAR[]), 'ON_LAND') AS on_land,
           i.associatedSequences IS NOT NULL AS has_seq, i.materialSampleID IS NOT NULL AS has_matsample,
           lower(left(i.organismQuantityType, 40)) AS oqt, lower(left(i.samplingProtocol, 80)) AS protocol,
           lower(left(i.\"type\", 30)) AS dc_type, lower(left(i.eventType, 30)) AS event_type,
           lower(left(i.establishmentMeans, 30)) AS est_means, lower(left(i.vitality, 20)) AS vitality,
           regexp_matches(lower(coalesce(i.identificationRemarks, '') || ' ' || coalesce(i.identificationReferences, '')), 'blast|dada2|asv|otu|metabarcod|barcod|sequenc|rdp|qiime|primer|pcr|genbank|bold|percent identity|confidence') AS id_dna,
           regexp_matches(lower(coalesce(i.occurrenceRemarks, '') || ' ' || coalesce(i.eventRemarks, '') || ' ' || coalesce(i.fieldNotes, '')), 'strand|carcass|dead |beach-cast|washed') AS rem_strand,
           regexp_matches(lower(coalesce(i.occurrenceRemarks, '') || ' ' || coalesce(i.eventRemarks, '') || ' ' || coalesce(i.fieldNotes, '') || ' ' || coalesce(i.locality, '')), 'captiv|aquarium|zoo |cultur|rehab|market|released|hatchery|purchased|laborator') AS rem_captive,
           i.identificationQualifier IS NOT NULL AS id_qualified,
           lower(left(i.identificationVerificationStatus, 24)) AS id_verif,
           i.samplingEffort IS NOT NULL AS has_effort,
           lower(left(i.degreeOfEstablishment, 24)) AS est_degree,
           i.footprintWKT IS NOT NULL AS has_footprint,
           i.dataGeneralizations IS NOT NULL OR i.informationWithheld IS NOT NULL AS generalized,
           CASE WHEN i.coordinateUncertaintyInMeters IS NULL THEN 'na' WHEN i.coordinateUncertaintyInMeters >= 100000 THEN 'ge100km' WHEN i.coordinateUncertaintyInMeters >= 25000 THEN 'ge25km' ELSE 'lt25km' END AS unc,
           (i.decimalLatitude * 2 = round(i.decimalLatitude * 2) AND i.decimalLongitude * 2 = round(i.decimalLongitude * 2)) AS xy_half,
           count(*) AS n, count(DISTINCT (i.decimalLatitude, i.decimalLongitude)) AS n_xy,
           min(i.date_year) AS yr_min, max(i.date_year) AS yr_max
    FROM r GROUP BY ALL
  ) TO '{f_out}' (FORMAT parquet)")

#' SQL of the GBIF scan: the snapshot's simple table carries no samplingProtocol, organismQuantityType or
#' associatedSequences, so the record-level method fields are basisOfRecord, occurrenceStatus, the issue flags,
#' establishmentMeans, media and the coordinate fields; species join by name (the snapshot has no AphiaID).
oq_gbif_scan_sql <- function(files, f_sp, f_out) glue("
  COPY (
    WITH r AS (SELECT u.aphia, g.*, coalesce(g.issue, []::VARCHAR[]) AS iss
               FROM read_parquet({files}) g JOIN '{f_sp}' u ON g.species = u.species WHERE g.decimallongitude IS NOT NULL)
    SELECT aphia, datasetkey, publishingorgkey, basisofrecord AS bor, occurrencestatus AS occ_status,
           floor((decimallongitude + 180) * 2)::INTEGER AS ix, floor((decimallatitude + 90) * 2)::INTEGER AS iy,
           list_contains(iss, 'COUNTRY_COORDINATE_MISMATCH') AS i_country,
           list_has_any(iss, ['PRESUMED_SWAPPED_COORDINATE','PRESUMED_NEGATED_LATITUDE','PRESUMED_NEGATED_LONGITUDE']) AS i_presumed,
           list_contains(iss, 'ZERO_COORDINATE') AS i_zero,
           list_contains(iss, 'TAXON_MATCH_FUZZY') AS i_fuzzy,
           list_has_any(iss, ['COORDINATE_REPROJECTION_SUSPICIOUS','COORDINATE_UNCERTAINTY_METERS_INVALID','COORDINATE_PRECISION_INVALID','FOOTPRINT_WKT_INVALID']) AS i_geo_other,
           lower(left(establishmentmeans, 30)) AS est_means,
           coalesce(len(mediatype), 0) > 0 AS has_media,
           coalesce(individualcount, 1) = 0 AS count0,
           (decimallatitude * 2 = round(decimallatitude * 2) AND decimallongitude * 2 = round(decimallongitude * 2)) AS xy_half,
           CASE WHEN coordinateuncertaintyinmeters IS NULL THEN 'na' WHEN coordinateuncertaintyinmeters >= 100000 THEN 'ge100km' WHEN coordinateuncertaintyinmeters >= 25000 THEN 'ge25km' ELSE 'lt25km' END AS unc,
           count(*) AS n, count(DISTINCT (decimallatitude, decimallongitude)) AS n_xy, min(\"year\") AS yr_min, max(\"year\") AS yr_max
    FROM r GROUP BY ALL
  ) TO '{f_out}' (FORMAT parquet)")

#' SQL of the OBIS year scan: the main scan keeps only the first and last year of a taxon x dataset x cell group,
#' which is exact for a quarter of the records. This lighter pass counts records per YEAR, with the few fields the
#' method class needs, the absence flag and the number of sampling events and dates behind each count.
oq_obis_year_sql <- function(files, f_sp, f_out) glue("
  COPY (
    WITH r AS (
      SELECT o.dataset_id, o.interpreted AS i, o.absence, o.dropped
      FROM read_parquet({files}, union_by_name = true) o
      WHERE o.interpreted.speciesid IN (SELECT aphia FROM '{f_sp}') AND o.interpreted.decimalLongitude IS NOT NULL)
    SELECT i.speciesid::INTEGER AS aphia, dataset_id,
           floor((i.decimalLongitude + 180) * 2)::INTEGER AS ix, floor((i.decimalLatitude + 90) * 2)::INTEGER AS iy,
           i.date_year::INTEGER AS yr, i.basisOfRecord AS bor, coalesce(absence, false) AS absence, coalesce(dropped, false) AS dropped,
           (regexp_matches(lower(coalesce(left(i.organismQuantityType, 40), '')), 'read|sequenc|asv|otu|amplicon|dna|copies')
              OR regexp_matches(lower(coalesce(i.identificationRemarks, '') || ' ' || coalesce(i.identificationReferences, '')), 'blast|dada2|asv|otu|metabarcod|barcod|sequenc|rdp|qiime|primer|pcr|genbank|bold|percent identity|confidence')
              OR (i.associatedSequences IS NOT NULL AND upper(regexp_replace(i.basisOfRecord, '[^A-Za-z]', '', 'g')) = 'MATERIALSAMPLE')) AS rec_dna,
           lower(left(i.samplingProtocol, 80)) AS protocol,
           count(*) AS n, count(DISTINCT i.eventID) AS n_event, count(DISTINCT i.eventDate) AS n_date
    FROM r GROUP BY ALL
  ) TO '{f_out}' (FORMAT parquet)")

#' SQL of the GBIF year scan (see oq_obis_year_sql); the simple table has no event id, so dates stand for visits
oq_gbif_year_sql <- function(files, f_sp, f_out) glue("
  COPY (
    SELECT u.aphia, g.datasetkey, floor((g.decimallongitude + 180) * 2)::INTEGER AS ix, floor((g.decimallatitude + 90) * 2)::INTEGER AS iy,
           g.\"year\"::INTEGER AS yr, g.basisofrecord AS bor, g.occurrencestatus AS occ_status,
           count(*) AS n, count(DISTINCT g.eventdate) AS n_date
    FROM read_parquet({files}) g JOIN '{f_sp}' u ON g.species = u.species WHERE g.decimallongitude IS NOT NULL
    GROUP BY ALL
  ) TO '{f_out}' (FORMAT parquet)")

#' GET a json url with the generic client name; NULL on failure
oq_get_json <- function(url, tries = 3) {
  h <- curl::new_handle(useragent = OQ_UA, timeout = 300)
  for (i in seq_len(tries)) {
    r <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = \(e) NULL)
    if (!is.null(r) && r$status_code == 200) return(jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE))
    Sys.sleep(i)
  }
  NULL
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
oq_txt <- function(x, n = 1500) substr(gsub("\\s+", " ", paste(unlist(x %||% ""), collapse = " ")), 1, n)

#' every OBIS dataset: title, abstract, keywords and the extensions it publishes (two pages of the dataset endpoint)
oq_obis_datasets <- function() {
  purrr::map_dfr(c(0, 5000), \(skip) {
    d <- oq_get_json(glue("https://api.obis.org/v3/dataset?size=5000&skip={skip}"))
    stopifnot("OBIS dataset endpoint did not answer" = !is.null(d))
    purrr::map_dfr(d$results, \(x) tibble::tibble(
      dataset   = x$id, title = oq_txt(x$title, 200), text = oq_txt(x$abstract),
      keywords  = oq_txt(purrr::map(x$keywords, "keyword"), 400),
      dna_ext   = any(grepl("dnaderiveddata", unlist(x$extensions %||% ""), ignore.case = TRUE)) || (x$statistics$DNADerivedData %||% 0) > 0,
      emof_ext  = any(grepl("measurementorfact", unlist(x$extensions %||% ""), ignore.case = TRUE)),
      n_dna_ext = as.numeric(x$statistics$DNADerivedData %||% 0), n_absence = as.numeric(x$statistics$absence %||% 0), n_occ = as.numeric(x$statistics$Occurrence %||% 0),
      ds_type   = x$core %||% NA_character_, gbif_uuid = x$gbif_uuid %||% NA_character_,
      node      = oq_txt(purrr::map(x$nodes, "name"), 120)))
  }) |> dplyr::distinct(dataset, .keep_all = TRUE)
}

#' the GBIF dataset records of `keys`, fetched 8 at a time into one json per key under dir_cache (kept across runs)
oq_gbif_datasets <- function(keys, dir_cache, fetch = TRUE) {
  fs::dir_create(dir_cache)
  f    <- file.path(dir_cache, paste0(keys, ".json"))
  todo <- !file.exists(f)
  if (fetch && any(todo)) for (ii in split(which(todo), ceiling(seq_along(which(todo)) / 2000)))
    curl::multi_download(
      glue("https://api.gbif.org/v1/dataset/{keys[ii]}"), f[ii], progress = FALSE, resume = FALSE,
      useragent = OQ_UA, multiplex = TRUE, multi_timeout = 1800)
  purrr::map2_dfr(keys, f, \(k, fi) {
    d <- tryCatch(jsonlite::fromJSON(fi, simplifyVector = FALSE), error = \(e) NULL)
    if (is.null(d) || is.null(d$key)) return(tibble::tibble(dataset = k, title = NA_character_, text = "", keywords = "", ds_type = NA_character_, org = NA_character_))
    sd <- d$samplingDescription %||% list()
    tibble::tibble(
      dataset  = k, title = oq_txt(d$title, 200),
      text     = oq_txt(list(substr(d$description %||% "", 1, 1500), sd$sampling, sd$methodSteps), 3000),
      keywords = oq_txt(purrr::map(d$keywordCollections, "keywords"), 400),
      ds_type  = d$type %||% NA_character_, org = d$publishingOrganizationKey %||% NA_character_)
  })
}

#' GBIF datasets that hold sequenced records (isSequenced) or publish the DNA-derived extension, with their counts
oq_gbif_dna_datasets <- function() {
  one <- function(q, col) {
    out <- list(); off <- 0
    repeat {
      d <- oq_get_json(glue("https://api.gbif.org/v1/occurrence/search?limit=0&{q}&facet=datasetKey&facetLimit=1000&facetOffset={off}"))
      stopifnot("GBIF facet endpoint did not answer" = !is.null(d))
      cc <- d$facets[[1]]$counts
      out <- c(out, cc); if (length(cc) < 1000) break
      off <- off + 1000
    }
    tibble::tibble(dataset = purrr::map_chr(out, "name"), !!col := purrr::map_dbl(out, "count"))
  }
  dplyr::full_join(one("isSequenced=true", "n_sequenced"), one("dwcaExtension=http://rs.gbif.org/terms/1.0/DNADerivedData", "n_dna_ext"), by = "dataset") |>
    dplyr::mutate(dplyr::across(c(n_sequenced, n_dna_ext), \(x) dplyr::coalesce(x, 0)))
}

# method classes ----
# ordered: the first class whose pattern matches wins. applied to title + keywords first (a strong statement of what
# the dataset is), then to the abstract / sampling text. a dataset matching nothing is "unclassified".
OQ_METHODS <- tibble::tribble(
  ~method,         ~label,                              ~pattern,
  "edna",          "eDNA / metabarcoding",              "\\bedna\\b|environmental dna|metabarcod|amplicon|\\b1[268]s\\b|\\bits[12]\\b|its region|\\basvs\\b|amplicon sequence variant|\\botus\\b|operational taxonomic|microbiome|metagenom",
  "barcode_seq",   "barcodes / sequence archives",      "insdc|genbank|\\bena\\b|barcode of life|\\bbold\\b|\\bibol\\b|dna barcod|sequence(s|d)?\\b|unite\\b|plutof",
  "telemetry",     "telemetry / tags",                  "telemetr|satellite[- ]?(tag|track|transmit)|argos|\\bptt\\b|biologg|geolocator|\\bgls\\b|gps[- ]?(tag|track|logger)|tracking|tagged|movebank|acoustic (tag|receiver|array)|animal[- ]borne",
  "acoustic",      "passive acoustics",                 "passive acoustic|hydrophone|\\bpam\\b|echosounder|acoustic (monitor|detect|survey|record)|click detector|sonobuoy",
  "imagery",       "imagery (camera, video, ROV)",      "camera|video|\\brov\\b|\\bbruvs?\\b|photo[- ]?id|photograph|imag(e|ery|ing)|drone|\\buav\\b|flowcam|zooscan|\\buvp\\b",
  "stranding",     "strandings / beach surveys",        "strand|beach(ed)? (bird|survey)|carcass|beachcast|wreck",
  "fishery",       "fishery-dependent (observers, catch)", "observer program|bycatch|by-catch|landings|fisher(y|ies) (observer|dependent|catch)|logbook|commercial (catch|fisher)|longline|purse seine",
  "survey_catch",  "sampling surveys (trawl, net, grab, plankton)", "trawl|bottom[- ]?(trawl|fish)|groundfish|\\bhaul|dredge|\\bgrab\\b|box ?core|sediment|benth|plankton|\\bcpr\\b|ichthyoplankton|bongo|net (tow|sampl)|seine|gillnet|electrofish|stock assessment|fish survey|research (vessel|cruise) survey|\\bibts\\b|multinet|niskin|\\bctd\\b",
  "survey_visual", "visual surveys (ship, air, dive)",  "aerial survey|line[- ]transect|ship(board)?[- ]?(based)? ?(survey|sighting)|sighting|at[- ]sea|seabird(s)? (at sea|survey|count)|visual (census|survey)|dive (survey|transect)|underwater visual|\\buvc\\b|belt transect|point count|census|whale watch|marine mammal (survey|observ)|cetacean (survey|sighting)|colony (count|census)|breeding bird|waterbird|\\bmonitoring\\b",
  "citizen",       "citizen science",                   "inaturalist|ebird|citizen|observation\\.org|waarneming|artportalen|artsobs|naturgucker|reef life survey|reef check|\\breef\\.org|happywhale|ispot|pl@ntnet|birdlife|volunteer|diver(s)? (log|record|report)|naturalist|bioblitz|questagame|redmap|nature ?watch|observado",
  "collection",    "museum / collection specimens",     "museum|collection|herbari|specimen|\\bnhm\\b|smithsonian|\\bnmnh\\b|\\bmcz\\b|vertnet|zoolog|ichthyolog|invertebrate zoology|natural history|type material",
  "literature",    "literature / compiled databases",   "literature|checklist|check-list|published (record|data)|plazi|treatment|bibliograph|historical record|atlas|inventory|red list|gazetteer|compilation|database of")
OQ_GENERALIZED <- "aggregated per|\\d[- ]degree (cell|grid|square)|gridded|generali[sz]ed|obscured|rounded to|centroid|\\b\\d+ ?km (grid|square)|atlas square|ices rectangle|statistical (area|rectangle)"

#' class of each text by OQ_METHODS (NA when nothing matches)
oq_class <- function(x) {
  x   <- dplyr::coalesce(x, "")
  out <- rep(NA_character_, length(x))
  for (i in seq_len(nrow(OQ_METHODS))) {
    hit <- is.na(out) & stringr::str_detect(x, stringr::regex(OQ_METHODS$pattern[i], ignore_case = TRUE))
    out[hit] <- OQ_METHODS$method[i]
  }
  out
}

#' method class of a dataset table (dataset, title, keywords, text): title + keywords first, then the text
oq_classify <- function(d) d |>
  dplyr::mutate(
    m_title        = oq_class(paste(title, keywords)),
    m_text         = oq_class(text),
    method         = dplyr::coalesce(m_title, m_text, "unclassified"),
    method_basis   = dplyr::case_when(!is.na(m_title) ~ "title", !is.na(m_text) ~ "text", TRUE ~ ""),
    ds_generalized = stringr::str_detect(paste(title, keywords, text), stringr::regex(OQ_GENERALIZED, ignore_case = TRUE))) |>
  dplyr::select(-m_title, -m_text)
