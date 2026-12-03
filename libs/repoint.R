# libs/repoint.R -- rewrite the host inside a published object (R2 migration; used by repoint_leftovers.qmd).
#
# A published object can carry absolute URLs of other objects. When the store moved from the AWS origin to the
# storage host, repoint_storage_host.qmd rewrote the manifest, the bundle and the pointer tables of every release.
# These helpers are the same three rewrites as functions, each with its own proof, so the artifact classes that
# notebook did not cover (score_cog.parquet, cog_3857.parquet, the published serve.duckdb, a static STAC tree)
# are rewritten by rules a fixture asserts (scripts/test_r2_only.R) and not by a one-off. Nothing here touches
# the network or a store: every function reads one local file and writes another.
#
#   repoint_json(src, dst, from, to)           text rewrite; the result still parses as JSON
#   repoint_parquet(src, dst, from, to)        every VARCHAR column that names `from`; same rows, same codec
#   repoint_duckdb_views(src, dst, from, to)   the views of a DuckDB file (their SQL); tables are never touched
#
# `from` and `to` are host bases without a trailing slash; only `<from>/` is replaced, so a host that merely
# starts with `from` (`...-public-other`) is left alone. A URL is also found PERCENT-ENCODED inside another URL's
# query (a tile link `...?url=https%3A%2F%2F<host>%2F<key>`): repoint_forms() gives every spelling that is
# rewritten, and repoint_residue() the needles that must be gone afterwards (the host and path without a scheme,
# plain and encoded), so a spelling nobody thought of fails the rewrite instead of surviving it.

#' The spellings of `<from>/` that are rewritten, with their replacements: plain, and percent-encoded with
#' upper-case and lower-case hex digits.
#' @return a data frame `from`, `to`
repoint_forms <- function(from, to) {
  enc <- function(x) utils::URLencode(paste0(x, "/"), reserved = TRUE)
  low <- function(x) gsub("(%[0-9A-F]{2})", "\\L\\1", x, perl = TRUE)
  f <- data.frame(from = c(paste0(from, "/"), enc(from), low(enc(from))), to = c(paste0(to, "/"), enc(to), low(enc(to))), stringsAsFactors = FALSE)
  f[!duplicated(f$from), ]
}
#' What must not survive a rewrite: `from` without its scheme, plain and percent-encoded.
repoint_residue <- function(from) {
  bare <- sub("^[a-z0-9]+://", "", from)
  unique(c(bare, utils::URLencode(bare, reserved = TRUE), tolower(utils::URLencode(bare, reserved = TRUE))))
}
#' How many times `<from>/` occurs in text, in any spelling of repoint_forms().
repoint_n <- function(txt, from) {
  forms <- repoint_forms(from, "x://x")$from
  sum(vapply(forms, function(f) sum(lengths(regmatches(txt, gregexpr(f, txt, fixed = TRUE)))), numeric(1)))
}
.repoint_text <- function(txt, from, to) { f <- repoint_forms(from, to); for (i in seq_len(nrow(f))) txt <- gsub(f$from[i], f$to[i], txt, fixed = TRUE); txt }
.repoint_left <- function(txt, from) any(vapply(repoint_residue(from), function(n) any(grepl(paste0(n, "/"), txt, fixed = TRUE) | grepl(paste0(n, "%2F"), txt, fixed = TRUE) | grepl(paste0(n, "%2f"), txt, fixed = TRUE)), logical(1)))
# SQL: nested replace() of every spelling, on the expression `x`
.repoint_sql <- function(x, from, to) { f <- repoint_forms(from, to); for (i in seq_len(nrow(f))) x <- sprintf("replace(%s, '%s', '%s')", x, f$from[i], f$to[i]); x }
.repoint_sql_has <- function(x, from) paste(sprintf("contains(%s, '%s')", x, repoint_forms(from, "x://x")$from), collapse = " OR ")

.repoint_hosts <- function(from, to) {
  ok <- function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x) && !grepl("['\"\\\\]", x)
  stopifnot("repoint: `from` and `to` are single host bases without quotes" = ok(from) && ok(to))
  from <- sub("/+$", "", from); to <- sub("/+$", "", to)
  stopifnot("repoint: the hosts must differ" = from != to)
  list(from = from, to = to)
}

#' Rewrite `<from>/` to `<to>/` in a JSON file, plain and percent-encoded (repoint_forms()).
#' @return the number of URLs rewritten (0: `dst` is a byte copy of `src`)
repoint_json <- function(src, dst, from, to) {
  h <- .repoint_hosts(from, to)
  txt <- readLines(src, warn = FALSE, encoding = "UTF-8")
  n   <- repoint_n(txt, h$from)
  dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
  if (n == 0) {
    stopifnot("repoint_json: the old host in a spelling this does not rewrite" = !.repoint_left(txt, h$from))
    file.copy(src, dst, overwrite = TRUE); return(0L)
  }
  out <- .repoint_text(txt, h$from, h$to)
  stopifnot("repoint_json: every old-host URL rewritten" = repoint_n(out, h$from) == 0 && !.repoint_left(out, h$from))
  jsonlite::fromJSON(paste(out, collapse = "\n"), simplifyVector = FALSE)                 # still JSON, or an error
  writeLines(out, dst, useBytes = TRUE)
  as.integer(n)
}

#' Rewrite `<from>/` to `<to>/` in every VARCHAR column of a Parquet file that names it.
#' The row count, the column names, types and order, and the compression codec are kept; every other value is
#' byte-for-byte what it was (asserted by an anti-join on the columns that were not rewritten).
#' @return a list: `rows`, `cols` (named integer: rows rewritten per column; empty when nothing names `from`),
#'   `compression`
repoint_parquet <- function(src, dst, from, to) {
  h <- .repoint_hosts(from, to)
  stopifnot("repoint_parquet: paths without quotes" = !grepl("'", paste0(src, dst), fixed = TRUE))
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  q    <- function(sql) DBI::dbGetQuery(con, sql)
  desc <- q(sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", src))
  rows <- q(sprintf("SELECT count(*) n FROM read_parquet('%s')", src))$n
  str_cols <- desc$column_name[desc$column_type == "VARCHAR"]
  qi   <- function(x) paste0('"', gsub('"', '""', x, fixed = TRUE), '"')
  n_by <- vapply(str_cols, function(cc) as.integer(q(sprintf(
    "SELECT count(*) n FROM read_parquet('%s') WHERE %s", src, .repoint_sql_has(qi(cc), h$from)))$n), integer(1))
  # the old host anywhere in a row, in any column type (a row cast to text), plain or encoded, without a scheme
  residue <- function(f) q(sprintf("SELECT count(*) n FROM read_parquet('%s') t WHERE %s", f,
    paste(sprintf("contains(t::VARCHAR, '%s')", unlist(lapply(repoint_residue(h$from), function(n) paste0(n, c("/", "%2F", "%2f"))))), collapse = " OR ")))$n
  cols <- n_by[n_by > 0]
  comp <- unique(q(sprintf("SELECT DISTINCT compression FROM parquet_metadata('%s')", src))$compression)
  comp <- if (length(comp) == 1 && comp %in% c("ZSTD", "SNAPPY", "GZIP", "UNCOMPRESSED", "LZ4_RAW", "BROTLI")) comp else "ZSTD"
  dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
  if (!length(cols)) {
    stopifnot("repoint_parquet: the old host outside a VARCHAR column, or in a spelling this does not rewrite" = residue(src) == 0)
    file.copy(src, dst, overwrite = TRUE); return(list(rows = rows, cols = cols, compression = comp))
  }
  repl <- paste(vapply(qi(names(cols)), function(cc) sprintf("%s AS %s", .repoint_sql(cc, h$from, h$to), cc), ""), collapse = ", ")
  DBI::dbExecute(con, sprintf("COPY (SELECT * REPLACE (%s) FROM read_parquet('%s')) TO '%s' (FORMAT PARQUET, COMPRESSION %s)",
                              repl, src, dst, comp))
  desc2 <- q(sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", dst))
  left  <- residue(dst)
  now   <- vapply(names(cols), function(cc) as.integer(q(sprintf(
    "SELECT count(*) n FROM read_parquet('%s') WHERE %s", dst, .repoint_sql_has(qi(cc), h$to)))$n), integer(1))
  # the rewrite, undone, is the source: nothing else moved (EXCEPT ALL both ways keeps duplicate rows honest)
  undo  <- paste(vapply(qi(names(cols)), function(cc) sprintf("%s AS %s", .repoint_sql(cc, h$to, h$from), cc), ""), collapse = ", ")
  diff  <- q(sprintf(paste0(
    "SELECT (SELECT count(*) FROM (SELECT * FROM read_parquet('%1$s') EXCEPT ALL SELECT * REPLACE (%3$s) FROM read_parquet('%2$s'))) + ",
    "(SELECT count(*) FROM (SELECT * REPLACE (%3$s) FROM read_parquet('%2$s') EXCEPT ALL SELECT * FROM read_parquet('%1$s'))) AS n"),
    src, dst, undo))$n
  stopifnot("repoint_parquet: row count unchanged" = q(sprintf("SELECT count(*) n FROM read_parquet('%s')", dst))$n == rows,
            "repoint_parquet: columns unchanged" = identical(desc[, 1:2], desc2[, 1:2]),
            "repoint_parquet: no old-host URL left, in any column or spelling" = left == 0,
            "repoint_parquet: every rewritten row names the new host" = all(now >= cols),
            "repoint_parquet: nothing but the host changed" = diff == 0)
  list(rows = rows, cols = cols, compression = comp)
}

#' Rewrite the views of a DuckDB file whose SQL names `<from>/` (HTTPS) or an `s3://` glob of `model_cell`.
#'
#' A copy of `src` is opened read-write and each such view is replaced: `<from>/` becomes `<to>/` in its SQL, and a
#' view that reads `model_cell` by a glob under `from_s3` (an `s3://bucket` URI: HTTPS has no glob) is rebuilt from
#' `model_cell_sql`, the statement `msens::model_cell_view_sql()` gives for the release's file list. DuckDB validates a
#' view when it is created, so a rewritten view that cannot read its source fails HERE. Tables, and views that name
#' neither host, are untouched (a `cell_model` view over a local path stays as it is).
#' @param from_s3 the retired `s3://bucket` whose globs are replaced; NULL: none expected
#' @param model_cell_sql the `CREATE OR REPLACE VIEW model_cell ...` statement for those; NULL: such a view is an error
#' @param pre SQL run first on the connection (`INSTALL httpfs; LOAD httpfs;` for a file whose views read HTTPS)
#' @return a data frame, one row per view: `view`, `action` (`https`, `model_cell`, `kept`)
repoint_duckdb_views <- function(src, dst, from, to, from_s3 = NULL, model_cell_sql = NULL, pre = NULL) {
  h <- .repoint_hosts(from, to)
  dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
  stopifnot("repoint_duckdb_views: src and dst differ" = normalizePath(src) != normalizePath(dst, mustWork = FALSE))
  file.copy(src, dst, overwrite = TRUE)
  con <- DBI::dbConnect(duckdb::duckdb(dst)); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  if (!is.null(pre)) DBI::dbExecute(con, pre)
  views <- function() DBI::dbGetQuery(con, "SELECT view_name, sql FROM duckdb_views() WHERE NOT internal ORDER BY view_name")
  tabs  <- function() DBI::dbGetQuery(con, "SELECT table_name FROM duckdb_tables() WHERE NOT internal ORDER BY table_name")$table_name
  v0 <- views(); t0 <- tabs()
  has_from <- function(sql) vapply(sql, function(x) repoint_n(x, h$from) > 0, logical(1), USE.NAMES = FALSE)
  is_http <- has_from(v0$sql)
  is_s3   <- if (is.null(from_s3)) rep(FALSE, nrow(v0)) else grepl(paste0(sub("/+$", "", from_s3), "/"), v0$sql, fixed = TRUE)
  stopifnot("repoint_duckdb_views: a view names both the https host and the s3 bucket" = !any(is_http & is_s3),
            "repoint_duckdb_views: the only s3:// view this knows how to rebuild is model_cell (pass model_cell_sql)" =
              !any(is_s3) || (all(v0$view_name[is_s3] == "model_cell") && is.character(model_cell_sql) && length(model_cell_sql) == 1))
  for (i in which(is_http)) {
    sql <- .repoint_text(v0$sql[i], h$from, h$to)
    DBI::dbExecute(con, sub("^\\s*CREATE\\s+VIEW\\b", "CREATE OR REPLACE VIEW", sql, perl = TRUE))
  }
  if (any(is_s3)) {
    stopifnot("repoint_duckdb_views: model_cell_sql replaces the model_cell view" = grepl("^CREATE OR REPLACE VIEW model_cell AS", model_cell_sql))
    DBI::dbExecute(con, model_cell_sql)
  }
  v1 <- views()
  left <- vapply(v1$sql, function(x) .repoint_left(x, h$from), logical(1), USE.NAMES = FALSE) |
    (if (is.null(from_s3)) FALSE else grepl(paste0(sub("/+$", "", from_s3), "/"), v1$sql, fixed = TRUE))
  stopifnot("repoint_duckdb_views: the same views exist" = identical(v0$view_name, v1$view_name),
            "repoint_duckdb_views: the same tables exist" = identical(t0, tabs()),
            "repoint_duckdb_views: no view names the old host" = !any(left),
            "repoint_duckdb_views: untouched views are unchanged" = identical(v0$sql[!is_http & !is_s3], v1$sql[!is_http & !is_s3]))
  DBI::dbExecute(con, "CHECKPOINT")
  data.frame(view = v0$view_name, action = ifelse(is_http, "https", ifelse(is_s3, "model_cell", "kept")), stringsAsFactors = FALSE)
}
