#!/usr/bin/env Rscript
# Host-parity gate for the R2 migration (plan: notes msens/plans_todo/2026-11-09 R2 migration, step 1).
#
# For every registered release and one object of every class the readers touch (registry files, manifest,
# app bundle JSON incl. a gzip-encoded shard, a pointer table, the view DB, a merged COG, a PMTiles, a cell
# tile), GET the object from the S3 origin and from the storage host and compare: the decoded bytes (md5),
# Content-Type, Content-Encoding (as a browser sees it: Accept-Encoding gzip), ETag, Accept-Ranges, and a
# Range 0-1023 on the Parquet (206 + Content-Range). A difference is a row in the output; the exit code is
# the number of differing rows. Read-only; needs only `curl` and the duckdb R package (for the pointer table).
#
# Differences the storage host makes ON PURPOSE are notes, not failures (2026-11-13, measured on v11 + v7):
# the edge transcodes a gzip-encoded JSON to zstd for a client that accepts it and marks the ETag weak (W/),
# a generic stored Content-Type (binary/octet-stream, application/octet-stream) gives way to the extension's
# type (application/vnd.apache.parquet, application/vnd.pmtiles), and a missing key is 404 where S3 says 403
# (no anonymous ListBucket). Bytes, status (except that 403/404 pair), Content-Encoding other than that
# transcoding, Accept-Ranges and Range answers must be identical.
#
#   Rscript scripts/storage_parity.R                       # every release
#   Rscript scripts/storage_parity.R v11 v10               # some
#   STORAGE_HOST=https://storage.oceanmetrics.io S3_BASE=https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public
suppressMessages({ library(jsonlite); library(DBI); library(duckdb) })
s3   <- Sys.getenv("S3_BASE", "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public")
host <- Sys.getenv("STORAGE_HOST", "https://storage.oceanmetrics.io")
args <- commandArgs(trailingOnly = TRUE)
vers <- fromJSON(paste0(s3, "/marine-atlas/versions.json"))$versions$ver
if (length(args)) vers <- intersect(vers, args)

hdr <- function(txt, name) { l <- grep(paste0("^", name, ":"), txt, ignore.case = TRUE, value = TRUE); if (!length(l)) "" else trimws(sub("^[^:]+:", "", l[length(l)])) }
fetch <- function(url, range = NULL, ae = "gzip, deflate, br, zstd") {
  tmp <- tempfile(); hf <- tempfile()
  a <- c("-s", "-S", "-D", hf, "-H", shQuote(paste("Accept-Encoding:", ae)), "-H", "Origin: https://marinesensitivity.org",
         if (!is.null(range)) c("-r", range), "--compressed", shQuote(paste0(url, "?cb=", as.integer(Sys.time()))), "-o", tmp)
  system2("curl", a, stdout = FALSE, stderr = FALSE)
  h <- if (file.exists(hf)) readLines(hf, warn = FALSE) else character()
  h <- h[nzchar(trimws(h))]
  code <- if (length(h)) sub("^HTTP/[0-9.]+ ([0-9]{3}).*$", "\\1", h[max(grep("^HTTP/", h))]) else ""
  b <- if (file.exists(tmp)) readBin(tmp, "raw", file.size(tmp)) else raw()
  # --compressed decodes one layer; a gzip magic left means a double encoding (or a gzip body sent without a header)
  layers <- 0L; while (length(b) > 2 && identical(b[1:2], as.raw(c(0x1f, 0x8b)))) { b <- memDecompress(b, "gzip"); layers <- layers + 1L }
  list(code = code, md5 = if (length(b)) digest::digest(b, algo = "md5", serialize = FALSE) else "",
       bytes = length(b), extra_gzip = layers, ct = hdr(h, "content-type"), ce = hdr(h, "content-encoding"),
       etag = hdr(h, "etag"), ar = hdr(h, "accept-ranges"), cr = hdr(h, "content-range"))
}
cmp <- function(ver, key, range = NULL) {
  a <- fetch(paste0(s3, "/", key), range); b <- fetch(paste0(host, "/", key), range)
  generic <- c("binary/octet-stream", "application/octet-stream", "")
  ct_a <- tolower(sub(";.*", "", a$ct)); ct_b <- tolower(sub(";.*", "", b$ct))
  etag_eq <- sub("^W/", "", a$etag) == sub("^W/", "", b$etag)
  transcoded <- a$ce == "gzip" && b$ce %in% c("zstd", "br") && a$md5 == b$md5
  missing_pair <- a$code == "403" && b$code == "404"
  diffs <- c(
    if (a$code != b$code && !missing_pair) sprintf("status %s vs %s", a$code, b$code),
    if (a$md5  != b$md5 && !missing_pair)  sprintf("bytes %s/%d vs %s/%d", substr(a$md5, 1, 8), a$bytes, substr(b$md5, 1, 8), b$bytes),
    if (b$extra_gzip > 0) sprintf("host body still gzip after decoding (%d layer)", b$extra_gzip),
    if (ct_a != ct_b && !(ct_a %in% generic) && !missing_pair) sprintf("content-type %s vs %s", a$ct, b$ct),
    if (a$ce != b$ce && !transcoded && !missing_pair) sprintf("content-encoding %s vs %s", a$ce, b$ce),
    if (!etag_eq && !missing_pair) sprintf("etag %s vs %s", a$etag, b$etag),
    if (a$ar != b$ar && !missing_pair) sprintf("accept-ranges %s vs %s", a$ar, b$ar),
    if (!is.null(range) && (a$code != "206" || a$cr != b$cr)) sprintf("range %s [%s] vs %s [%s]", a$code, a$cr, b$code, b$cr))
  notes <- c(if (transcoded) sprintf("edge transcodes gzip -> %s (weak etag)", b$ce),
             if (ct_a != ct_b && ct_a %in% generic) sprintf("content-type %s -> %s", a$ct, b$ct),
             if (missing_pair) "missing key: 403 on S3, 404 on the host")
  data.frame(ver = ver, key = key, range = if (is.null(range)) "" else range, status = b$code,
             ok = !length(diffs), diff = paste(diffs, collapse = "; "), note = paste(notes, collapse = "; "), stringsAsFactors = FALSE)
}
pointer_sample <- function(ver) {
  con <- dbConnect(duckdb()); on.exit(dbDisconnect(con, shutdown = TRUE))
  dbExecute(con, "INSTALL httpfs; LOAD httpfs;")
  f <- function(t) tryCatch(dbGetQuery(con, sprintf("SELECT asset_url FROM read_parquet('%s/marine-atlas/%s/tables/%s.parquet') WHERE asset_url LIKE '%%.tif' OR asset_url LIKE '%%.pmtiles'", s3, ver, t)), error = function(e) NULL)
  na <- f("native_asset"); if (is.null(na)) na <- f("model_asset"); if (is.null(na) || !nrow(na)) return(character())
  u <- na$asset_url; u <- sub(paste0("^", s3, "/"), "", u)
  c(tif = u[grepl("\\.tif$", u)][1], pmtiles = u[grepl("\\.pmtiles$", u)][1])
}
rows <- list(cmp("-", "marine-atlas/versions.json"), cmp("-", "marine-atlas/latest.txt"), cmp("-", "marine-atlas/assets.parquet"))
for (v in vers) {
  p <- paste0("marine-atlas/", v)
  rows <- c(rows, list(cmp(v, paste0(p, "/manifest.json")), cmp(v, paste0(p, "/app/boot.json")), cmp(v, paste0(p, "/app/taxa.json")),
                       cmp(v, paste0(p, "/app/taxon/00.json")), cmp(v, paste0(p, "/app/alias/00.json")), cmp(v, paste0(p, "/app/taxon.parquet")),
                       cmp(v, paste0(p, "/app/taxon.parquet"), "0-1023"), cmp(v, paste0(p, "/serve/serve.duckdb"))))
  ps <- tryCatch(pointer_sample(v), error = function(e) character())
  for (k in ps[!is.na(ps)]) rows <- c(rows, list(cmp(v, k), cmp(v, k, "0-1023")))
}
out <- do.call(rbind, rows)
out <- out[out$status != "404" | out$range == "", ]   # a class a release does not publish is a 404 on both sides; keep the row, it is ok when equal
bad <- out[!out$ok, ]
cat(sprintf("storage parity %s vs %s: %d checks, %d differ, %d with a deliberate host difference noted\n", host, s3, nrow(out), nrow(bad), sum(nzchar(out$note))))
if (nrow(bad)) print(bad[, c("ver", "key", "range", "status", "diff")], row.names = FALSE, right = FALSE)
d <- "_output/logs"; dir.create(d, showWarnings = FALSE, recursive = TRUE)
write.csv(out, file.path(d, "storage_parity.csv"), row.names = FALSE)
quit(status = min(nrow(bad), 120L))
