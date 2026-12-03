# libs/om_publish.R -- the ONE way a notebook writes the public bucket (R2 migration, decision 1, 2026-11-13).
#
# THE SWITCH FOR "R2 ONLY": `OM_STORE=r2` in the environment of the render (or of the shell that starts it, or
# `Sys.setenv(OM_STORE = "r2")`, or one line `OM_STORE=r2` in the repo's `.Renviron`). om_store() reads it, every
# om_publish() call passes it to the publisher as `--only-r2`, and the S3 leg is skipped: no `aws` call is made and
# no AWS credential is needed (om_publish_ready()). Unset, the publisher's own default applies: `both`, R2 first then
# S3. `OM_STORE=s3` is refused here: R2 is the store, and a publish that skips it publishes nothing a reader sees.
# The default is NOT changed yet (Ben flips it when S3 goes read-only); `Rscript scripts/check_om_store.R` shows
# both modes as dry runs.
#
# Every publish goes through the Ocean Metrics publisher `om-publish.sh` (oceanmetrics/platform/scripts): a local
# folder or file to a key prefix of the stores om_store() names, never a delete, dry run by
# default, content types from the extension (parquet -> application/vnd.apache.parquet, pmtiles -> application/vnd.pmtiles),
# and a refusal (exit 3) to overwrite an edge-immutable key (a content-hash-named .tif/.pmtiles under marine-atlas/;
# the publisher's is_immutable rule, mirrored from the Worker) with different bytes. The credentials are the publisher's (~/.config/oceanmetrics/), never a repo's.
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

#' Which stores a publish writes: `OM_STORE`, "both" (R2 then S3; the default until Ben flips it) or "r2" (R2 only).
#' "s3" alone is refused: nothing reads the AWS bucket any more, so it is never the only target of an MST publish.
om_store <- function(x = Sys.getenv("OM_STORE", "both")) {
  x <- tolower(trimws(x)); if (!nzchar(x)) x <- "both"
  if (identical(x, "s3")) stop("OM_STORE=s3: R2 is the store; an MST publish writes R2 (OM_STORE=r2) or both (unset)")
  stopifnot("OM_STORE is both or r2" = x %in% c("both", "r2"))
  x
}
#' The stores of om_store(), for a log line: "R2" or "R2 then S3".
om_store_label <- function(store = om_store()) if (store == "r2") "R2" else "R2 then S3"

#' The publisher's arguments for one publish (no side effect; what om_publish() runs and the tests assert).
om_publish_args <- function(local, prefix, really = FALSE, include = NULL, exclude = NULL, last = NULL, type = NULL,
                            cache_control = NULL, content_encoding = NULL, keep_history = FALSE, as = NULL,
                            size_only = FALSE, store = om_store()) {
  store <- om_store(store)
  # system2() runs through a shell: every value is quoted so a glob like `*.json` reaches om-publish, not the shell
  flag <- function(opt, vals) unlist(lapply(vals, function(v) c(opt, shQuote(v))))
  c(if (isTRUE(really)) "--really" else "--dry-run",
    if (store == "r2") "--only-r2",                       # explicit, so the S3 leg is skipped whatever the publisher's own default
    if (isTRUE(keep_history)) "--keep-history", if (isTRUE(size_only)) "--size-only",
    flag("--as", as), flag("--include", include), flag("--exclude", exclude), flag("--last", last),
    flag("--type", type), flag("--cache-control", cache_control), flag("--content-encoding", content_encoding),
    shQuote(local), shQuote(prefix))
}

#' Publish a local folder or file to a prefix of the public bucket through om-publish (the stores of om_store()).
#' @param local a directory or one file
#' @param prefix the key prefix, e.g. "marine-atlas/v11/tables"; an `s3://bucket/prefix` path (the repo's `s3_atlas`
#'   and friends) is accepted and stripped to its prefix here, in one place
#' @param really upload; FALSE = the publisher's dry run (read-only listing of what would change)
#' @param include,exclude,last bash globs over the path relative to `local` (`*` crosses `/`); repeatable
#' @param type "ext=content/type" overrides; repeatable
#' @param cache_control,content_encoding headers of every file uploaded by this call
#' @param keep_history copy each object that will change to _history/<date>/ on R2 before overwriting
#' @param as publish a single file under another name
#' @param size_only compare by size, not checksum
#' @param what a label for the error message
#' @param store "both" or "r2": om_store(), i.e. `OM_STORE`
#' @param run for tests: `function(bin, args) -> lines with attribute status`; default `system2()`
#' @return the publisher's output lines (invisibly), with attributes `really` and `store`
om_publish <- function(local, prefix, really = FALSE, include = NULL, exclude = NULL, last = NULL, type = NULL,
                       cache_control = NULL, content_encoding = NULL, keep_history = FALSE, as = NULL,
                       size_only = FALSE, what = prefix, store = om_store(), run = NULL) {
  local  <- path.expand(local)
  prefix <- om_prefix(prefix)
  stopifnot("om_publish: local path must exist" = file.exists(local),
            "om_publish: a key prefix, never the bucket root" = nzchar(prefix) && prefix != "/")
  args <- om_publish_args(local, prefix, really = really, include = include, exclude = exclude, last = last, type = type,
                          cache_control = cache_control, content_encoding = content_encoding, keep_history = keep_history,
                          as = as, size_only = size_only, store = store)
  if (is.null(run)) run <- function(bin, args) system2(bin, args, stdout = TRUE, stderr = TRUE)
  out <- run(om_publish_bin(), args)
  st  <- attr(out, "status"); if (is.null(st)) st <- 0L
  cat(paste(out, collapse = "\n"), "\n")
  if (st == 3) stop("om-publish ", what, ": an immutable key would be overwritten with different bytes (exit 3)")
  if (st != 0) stop("om-publish ", what, " failed (exit ", st, ")")
  invisible(structure(out, really = isTRUE(really), store = om_store(store)))
}

#' The key prefix of a repo path: `s3://bucket/marine-atlas/v11` (libs/paths.R `s3_atlas`, an s3:// URI of the R2
#' bucket used as a key root) -> `marine-atlas/v11`; a plain prefix is returned as is.
om_prefix <- function(x) {
  stopifnot("om_prefix: one character prefix" = is.character(x) && length(x) == 1)
  x <- sub("^s3://[^/]+/", "", x); x <- sub("/+$", "", x)
  stopifnot("om_prefix: a key prefix has no scheme, host or leading slash" = !grepl("^(/|https?://|s3://)", x))
  x
}

#' Is the publisher usable HERE: the script, its rclone wrapper (the R2 keys) and, while S3 is a target, aws
#' credentials. A credential-less machine must learn this before an expensive build, not at the first upload.
#' @return TRUE, or FALSE with attribute `why`
om_publish_ready <- function(store = om_store()) {
  store <- om_store(store)
  why <- character()
  if (is.null(tryCatch(om_publish_bin(), error = function(e) NULL))) why <- c(why, "om-publish.sh not found (set OM_PUBLISH)")
  rc <- path.expand(Sys.getenv("OM_RCLONE", "~/.config/oceanmetrics/rclone-r2.sh"))
  if (!file.exists(rc)) why <- c(why, paste("rclone wrapper (R2 keys) missing:", rc))
  if (store != "r2" && !identical(0L, suppressWarnings(system2(Sys.getenv("OM_AWS", "aws"), c("sts", "get-caller-identity"),
                                                                stdout = FALSE, stderr = FALSE))))
    why <- c(why, "aws credentials not usable (sts get-caller-identity failed)")
  structure(length(why) == 0, why = why)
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
