# libs/server_pull.R -- the server fetches PUBLISHED objects from the storage host (R2 migration, 2026-12).
#
# The server keeps a local copy of a release's `tables/` (release_marine-atlas.qmd, DEPLOY_TABLES): its views read
# local Parquet, not the store. Until 2026-12 the server pulled that copy with the AWS CLI's sync from the AWS
# bucket. R2 is the only store now, and the server holds no store credential, so it pulls each object
# anonymously over HTTPS from the storage host, the way repoint_storage_host.qmd installs the pointer tables
# (REPOINT_SERVER): `curl` into a `.new` file, a size check against what was published, then an atomic `mv`
# (DuckDB opens a Parquet per query, so the views follow at once and never see a half-written file).
#
#   source(here::here("libs/server_pull.R"))
#   cmd <- server_pull_cmd(glue("{atlas_http}/{ver}/tables"), files, sizes, srv_tables)
#   out <- system2("ssh", c("msens", shQuote(cmd)), stdout = TRUE, stderr = TRUE)   # prints PULL_OK <n> on success
#
# Pulling stays the stronger guarantee the notebook describes: the server ends up holding exactly what was
# PUBLISHED (every size is asserted), not whatever is staged on the machine driving the release.

#' The shell command the server runs to mirror a set of published files into a directory.
#' @param url_base HTTPS folder of the published files (no trailing slash), on the storage host
#' @param files file names (no path) to fetch; the directory ends up holding exactly these `ext` files
#' @param sizes the published size of each, in bytes (the local staged files' sizes): a download of any other size fails
#' @param dst the server directory
#' @param ext extension of the files this directory mirrors: a stale one not in `files` is removed (what `--delete` did)
#' @param ok the marker echoed only when every file was fetched, verified and installed
#' @return one shell command string (`set -e`; the first failure stops it and no marker is printed)
server_pull_cmd <- function(url_base, files, sizes, dst, ext = "parquet", ok = "PULL_OK") {
  stopifnot("server_pull: an https:// folder" = is.character(url_base) && length(url_base) == 1 && grepl("^https://[^ '\"]+$", url_base),
            "server_pull: file names, no paths or shell characters" = is.character(files) && length(files) > 0 && all(grepl("^[A-Za-z0-9._=-]+$", files)),
            "server_pull: unique file names" = !anyDuplicated(files),
            "server_pull: one positive size per file" = is.numeric(sizes) && length(sizes) == length(files) && all(is.finite(sizes) & sizes > 0),
            "server_pull: an absolute server directory" = is.character(dst) && length(dst) == 1 && grepl("^/[A-Za-z0-9._/-]+$", dst) && !grepl("(^|/)\\.\\.(/|$)", dst),
            "server_pull: a plain extension" = grepl("^[a-z0-9]+$", ext))
  url_base <- sub("/+$", "", url_base); dst <- sub("/+$", "", dst)
  one <- sprintf(paste0(
    "curl -sSf --retry 5 --retry-delay 5 -o %1$s/%2$s.new '%3$s/%2$s'; ",
    "test \"$(stat -c %%s %1$s/%2$s.new)\" = %4$s || { echo \"SIZE_MISMATCH %2$s\" >&2; rm -f %1$s/%2$s.new; exit 1; }; ",
    "mv -f %1$s/%2$s.new %1$s/%2$s; "),
    dst, files, url_base, format(sizes, scientific = FALSE, trim = TRUE))
  keep <- paste(sprintf("! -name '%s'", files), collapse = " ")
  paste0("set -e; mkdir -p ", dst, "; ", paste(one, collapse = ""),
         # what the sync's --delete did: a table the release no longer publishes does not linger beside the new ones
         "find ", dst, " -maxdepth 1 -type f -name '*.", ext, "' ", keep, " -delete; ",
         "echo ", ok, " ", length(files))
}
