# libs/store_delete.R -- the ONE way a script deletes from the public bucket (R2 migration, 2026-12).
#
# om-publish never deletes (libs/om_publish.R), so the two deleters of this repo (scripts/store_gc.R: catalogued
# objects no release points at; scripts/prune_legacy_native.R: pre-store copies under {ver}/native/) need their own
# way in. It is the SAME door om-publish writes R2 through: the Ocean Metrics rclone wrapper
# (`~/.config/oceanmetrics/rclone-r2.sh`, `OM_RCLONE`; the R2 keys live with it, never in a repo) and its remote
# `r2:<OM_R2_BUCKET>`. Rules, each asserted by scripts/test_r2_only.R:
#
#   * DRY RUN BY DEFAULT: `really = FALSE` passes `--dry-run`, and rclone prints what it would delete. The scripts
#     set `really` only from their explicit `--go`.
#   * it REFUSES when the R2 remote is missing (no wrapper on this machine): a deleter that cannot reach the store
#     must stop, not fall back to another tool or another bucket.
#   * R2 is the store. The retired AWS bucket is touched only while it still exists AND `STORE_DELETE_S3=1` is set
#     (off by default) together with `OM_S3_BUCKET=<its name>` (no default), through the wrapper's `s3:` remote,
#     never through the AWS CLI. Remove this leg (and STORE_DELETE_S3) when the AWS bucket is deleted.
#   * only keys under the atlas root (`marine-atlas/`), never `_history/`, never the bucket root, never a `..`.
#   * `rclone delete`, never `purge` and never `sync`: exact keys from a list file, or one prefix with excludes.
#
#   source(here::here("libs/store_delete.R"))
#   store_delete(keys = c("marine-atlas/cog/usa05/<hash>.tif"), really = go)
#   store_delete(prefix = "marine-atlas/v8/native", exclude = "gm/**", really = go)
#   store_size("marine-atlas/v8/native")          # read-only: objects and bytes on R2

store_delete_rclone <- function() path.expand(Sys.getenv("OM_RCLONE", "~/.config/oceanmetrics/rclone-r2.sh"))

#' The remotes a delete acts on: R2 always; the retired AWS bucket only behind STORE_DELETE_S3=1.
#' @return named character vector, `r2` first
store_delete_remotes <- function(s3 = identical(Sys.getenv("STORE_DELETE_S3"), "1")) {
  r <- c(r2 = paste0("r2:", Sys.getenv("OM_R2_BUCKET", "oceanmetrics-io-public-enam")))
  if (isTRUE(s3)) {
    # no default: the retired bucket is named by whoever opts in, so this file names no AWS bucket
    b <- Sys.getenv("OM_S3_BUCKET")
    if (!nzchar(b)) stop("STORE_DELETE_S3=1 needs OM_S3_BUCKET (the name of the retired AWS bucket): it has no default here")
    r <- c(r, s3 = paste0("s3:", b))
  }
  r
}

#' Is the R2 remote reachable from this machine (the wrapper exists)? FALSE with attribute `why` otherwise.
store_delete_ready <- function(rclone = store_delete_rclone()) {
  ok <- nzchar(rclone) && (file.exists(rclone) || nzchar(Sys.which(rclone)))
  structure(ok, why = if (!ok) paste0("the rclone wrapper (the R2 remote) is missing: ", rclone, " (OM_RCLONE)"))
}

# a key or prefix a delete may name: under the atlas root, no `..`, no _history/, no leading slash, not the root itself
store_delete_check <- function(x, root = "marine-atlas") {
  stopifnot("store_delete: keys are a non-empty character vector" = is.character(x) && length(x) > 0 && !anyNA(x))
  x <- sub("/+$", "", x)
  bad <- !startsWith(x, paste0(root, "/")) | grepl("(^|/)\\.\\.?(/|$)", x) | grepl("(^|/)_history(/|$)", x) | grepl("^/|//", x) |
    grepl("[\r\n\t]", x)
  if (any(bad)) stop("store_delete: refused, not a key under ", root, "/ (or a _history/ or relative path): ",
                     paste(utils::head(x[bad], 3), collapse = ", "))
  x
}

#' rclone arguments of one delete on one remote (no side effect; what store_delete() runs and the tests assert).
#' Exactly one of `list_file` (a file of keys relative to `remote`, one per line) and `prefix`.
store_delete_args <- function(remote, list_file = NULL, prefix = NULL, exclude = NULL, really = FALSE) {
  stopifnot("store_delete: exactly one of keys (list_file) and prefix" = xor(is.null(list_file), is.null(prefix)),
            "store_delete: a remote is `name:bucket`" = is.character(remote) && length(remote) == 1 && grepl("^[^:/]+:[^/]+$", remote))
  c("delete",
    if (!is.null(list_file)) c(shQuote(remote), "--files-from-raw", shQuote(list_file), "--no-traverse")
    else c(shQuote(paste0(remote, "/", prefix)), unlist(lapply(exclude, function(e) c("--exclude", shQuote(e))))),
    "--stats", "0", "-v",
    if (!isTRUE(really)) "--dry-run")
}

#' Delete exact keys, or everything under one prefix, from R2 (and, behind STORE_DELETE_S3=1, the retired AWS bucket).
#' @param keys full keys (`marine-atlas/...`); or
#' @param prefix one prefix (`marine-atlas/v8/native`), with
#' @param exclude rclone filter patterns relative to the prefix (`gm/**`) that are kept
#' @param really delete; FALSE (the default) is rclone's dry run: it prints what would go and removes nothing
#' @param s3 also the retired AWS bucket (default: `STORE_DELETE_S3=1`)
#' @param run for tests: `function(bin, args) -> lines with attribute status`; default `system2()`
#' @return a data frame, one row per remote: `store`, `remote`, `n` (objects deleted, or that would be), `really`
store_delete <- function(keys = NULL, prefix = NULL, exclude = NULL, really = FALSE,
                         s3 = identical(Sys.getenv("STORE_DELETE_S3"), "1"), rclone = store_delete_rclone(), run = NULL) {
  stopifnot("store_delete: exactly one of keys and prefix" = xor(is.null(keys), is.null(prefix)))
  rdy <- store_delete_ready(rclone)
  if (!rdy) stop("store_delete: refused, ", attr(rdy, "why"), ". nothing is deleted without the R2 remote")
  if (!is.null(keys)) keys <- unique(store_delete_check(keys)) else {
    stopifnot("store_delete: one prefix" = length(prefix) == 1)
    prefix <- store_delete_check(prefix)
    stopifnot("store_delete: a prefix below a release or store folder, not the atlas root's first level" = lengths(strsplit(prefix, "/")) >= 3)
  }
  if (is.null(run)) run <- function(bin, args) suppressWarnings(system2(bin, args, stdout = TRUE, stderr = TRUE))
  lf <- NULL
  if (!is.null(keys)) { lf <- tempfile("store_delete_", fileext = ".txt"); writeLines(keys, lf); on.exit(unlink(lf), add = TRUE) }
  remotes <- store_delete_remotes(s3)
  rows <- lapply(names(remotes), function(nm) {
    out <- run(rclone, store_delete_args(remotes[[nm]], list_file = lf, prefix = prefix, exclude = exclude, really = really))
    st  <- attr(out, "status"); if (is.null(st)) st <- 0L
    # exit 3: the prefix does not exist on this remote (nothing to delete there); anything else non-zero is a failure
    if (!st %in% c(0L, 3L)) stop("store_delete: rclone delete failed on ", remotes[[nm]], " (exit ", st, "): ",
                                 paste(utils::tail(out[nzchar(out)], 3), collapse = " "))
    n <- sum(grepl(if (isTRUE(really)) ": Deleted$" else "Skipped delete as --dry-run is set", out))
    cat(sprintf("%s  %s %d object(s) on %s%s\n", nm, if (isTRUE(really)) "deleted" else "would delete", n, remotes[[nm]],
                if (isTRUE(really)) "" else "  (dry run)"))
    data.frame(store = nm, remote = remotes[[nm]], n = n, really = isTRUE(really), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' Objects and bytes under a prefix of R2 (read-only: `rclone size --json`). A prefix that does not exist is 0 / 0.
#' @return named numeric `c(n = , bytes = )`
store_size <- function(prefix, remote = store_delete_remotes(FALSE)[["r2"]], rclone = store_delete_rclone(), run = NULL) {
  prefix <- store_delete_check(prefix)
  rdy <- store_delete_ready(rclone); if (!rdy) stop("store_size: ", attr(rdy, "why"))
  if (is.null(run)) run <- function(bin, args) suppressWarnings(system2(bin, args, stdout = TRUE, stderr = FALSE))
  out <- run(rclone, c("size", "--json", shQuote(paste0(remote, "/", prefix))))
  st  <- attr(out, "status"); if (is.null(st)) st <- 0L
  if (st == 3L || !length(out)) return(c(n = 0, bytes = 0))
  if (st != 0L) stop("store_size: rclone size failed on ", remote, "/", prefix, " (exit ", st, ")")
  j <- jsonlite::fromJSON(paste(out, collapse = ""))
  c(n = as.numeric(j$count), bytes = as.numeric(j$bytes))
}
