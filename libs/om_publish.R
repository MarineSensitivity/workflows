# libs/om_publish.R -- the ONE way a notebook writes the public bucket (R2 migration, decision 1, 2026-11-13).
#
# Every publish goes through the Ocean Metrics publisher `om-publish.sh` (oceanmetrics/platform/scripts): a local
# folder or file to a key prefix of BOTH stores, R2 first then S3 (`OM_STORE` narrows it), never a delete, dry run by
# default, content types from the extension (parquet -> application/vnd.apache.parquet, pmtiles -> application/vnd.pmtiles),
# and a refusal (exit 3) to overwrite an edge-immutable key (content-hash-named .tif/.pmtiles/.parquet under
# marine-atlas/) with different bytes. The credentials are the publisher's (~/.config/oceanmetrics/), never a repo's.
#
#   source(here::here("libs/om_publish.R"))
#   om_publish(dir_tables, glue("marine-atlas/{ver}/tables"), really = do_s3)
#   om_publish(f_manifest, glue("marine-atlas/{ver}"), really = do_s3, cache_control = "no-cache", keep_history = TRUE)
#   om_publish(dir_app_gz, glue("marine-atlas/{ver}/app"), really = do_s3, content_encoding = "gzip",
#              type = "json=application/json", last = "boot.json")
#
# `really = FALSE` (every notebook's default, the publishing flag unset) runs the publisher's dry run: both stores are
# listed read-only and the would-be uploads printed, so a notebook render without its flag still exercises the call.
# An object the caller gzipped is published with `content_encoding = "gzip"` (the app bundle: shards and boot.json);
# `om_gzip_copy()` makes those copies. `last` names the file a reader must never see before the rest (boot.json,
# manifest.json); `keep_history` copies a changed object to <top>/_history/<date>/ on R2 first (manifest.json).

om_publish_bin <- function() {
  b <- path.expand(Sys.getenv("OM_PUBLISH", "~/Github/oceanmetrics/platform/scripts/om-publish.sh"))
  if (!file.exists(b)) stop("om-publish not found at ", b, " (set OM_PUBLISH; clone oceanmetrics/platform)")
  b
}

#' Publish a local folder or file to a prefix of the public bucket through om-publish (R2 then S3).
#' @param local a directory or one file
#' @param prefix the key prefix, e.g. "marine-atlas/v11/tables" (no leading slash, no scheme, no host)
#' @param really upload; FALSE = the publisher's dry run (read-only listing of what would change)
#' @param include,exclude,last bash globs over the path relative to `local` (`*` crosses `/`); repeatable
#' @param type "ext=content/type" overrides; repeatable
#' @param cache_control,content_encoding headers of every file uploaded by this call
#' @param keep_history copy each object that will change to _history/<date>/ on R2 before overwriting
#' @param as publish a single file under another name
#' @param size_only compare by size, not checksum
#' @param what a label for the error message
#' @return the publisher's output lines (invisibly), with attribute `really`
om_publish <- function(local, prefix, really = FALSE, include = NULL, exclude = NULL, last = NULL, type = NULL,
                       cache_control = NULL, content_encoding = NULL, keep_history = FALSE, as = NULL,
                       size_only = FALSE, what = prefix) {
  local <- path.expand(local)
  stopifnot("om_publish: local path must exist" = file.exists(local),
            "om_publish: prefix is one key prefix without scheme, host or leading slash" =
              is.character(prefix) && length(prefix) == 1 && !grepl("^(/|s3://|https?://)", prefix),
            "om_publish: a key prefix, never the bucket root" = nzchar(prefix) && prefix != "/")
  flag <- function(opt, vals) unlist(lapply(vals, function(v) c(opt, v)))
  args <- c(if (isTRUE(really)) "--really" else "--dry-run",
            if (isTRUE(keep_history)) "--keep-history", if (isTRUE(size_only)) "--size-only",
            flag("--as", as), flag("--include", include), flag("--exclude", exclude), flag("--last", last),
            flag("--type", type), flag("--cache-control", cache_control), flag("--content-encoding", content_encoding),
            shQuote(local), prefix)
  out <- system2(om_publish_bin(), args, stdout = TRUE, stderr = TRUE)
  st  <- attr(out, "status"); if (is.null(st)) st <- 0L
  cat(paste(out, collapse = "\n"), "\n")
  if (st == 3) stop("om-publish ", what, ": an immutable key would be overwritten with different bytes (exit 3)")
  if (st != 0) stop("om-publish ", what, " failed (exit ", st, ")")
  invisible(structure(out, really = isTRUE(really)))
}

#' gzip copies of files under `src_dir`, same relative names, under `dst_dir` (what om_publish(content_encoding = "gzip") uploads)
om_gzip_copy <- function(src_dir, keys, dst_dir) {
  for (k in keys) {
    d <- file.path(dst_dir, k); dir.create(dirname(d), recursive = TRUE, showWarnings = FALSE)
    st <- system2("gzip", c("-9", "-n", "-c", shQuote(file.path(src_dir, k))), stdout = d)
    if (!identical(as.integer(st), 0L)) stop("gzip failed for ", k)
  }
  invisible(dst_dir)
}
