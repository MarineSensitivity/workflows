#!/usr/bin/env Rscript
# verify_asset_store.R: compare the store prefixes of the bucket with the catalog (assets.parquet) -- READ ONLY.
#
#   Rscript scripts/verify_asset_store.R <assets.parquet> [--prefix cog/usa05 --prefix cog/global05 --prefix native]
#                                        [--base https://storage.oceanmetrics.io] [--root marine-atlas] [--sample 200]
#
# Lists each store prefix through the storage host's JSON listing (msens::storage_list(via = "host"): anonymous,
# a thousand objects a request, and the only listing that carries the ETag) and checks, BOTH ways:
#   * every catalog row exists under its key, with the catalogued size and (for a single-part object) ETag == md5
#   * nothing exists under a store prefix that the catalog does not list (an unexpected object)
# (--write-missing FILE writes the missing keys, one per line, so a failed copy/upload can be retried for just those)
# then HEADs a random sample of the catalog's keys anonymously over HTTPS (public readability + content type).
# Prints a summary and exits 0 only when there is no difference; exit 1 otherwise. Never writes anything.
suppressMessages({library(arrow); library(dplyr); library(msens)})
a <- commandArgs(TRUE)
opt <- function(flag, default = NULL) { i <- which(a == flag); if (length(i)) a[i + 1] else default }
many <- function(flag) { i <- which(a == flag); if (length(i)) a[i + 1] else character() }
cat_path <- a[1]; stopifnot("usage: verify_asset_store.R <assets.parquet> [--prefix P ...]" = !is.na(cat_path) && file.exists(cat_path))
base <- sub("/+$", "", opt("--base", atlas_bases()$store)); root <- opt("--root", "marine-atlas")
stopifnot("--bucket is retired with the AWS bucket: the store is listed through --base (the storage host)" = !"--bucket" %in% a)
prefixes <- many("--prefix"); if (!length(prefixes)) prefixes <- c("cog/usa05", "cog/global05", "native")
n_sample <- as.integer(opt("--sample", "200"))
write_missing <- opt("--write-missing")        # optional: write the catalog keys missing from the bucket here, one per line (a retry list)

cat_ <- as.data.frame(read_parquet(cat_path))
stopifnot("catalog needs key, bytes, md5" = all(c("key", "bytes", "md5") %in% names(cat_)), !anyDuplicated(cat_$key))
cat_ <- cat_[Reduce(`|`, lapply(prefixes, function(p) startsWith(cat_$key, paste0(p, "/")))), ]

list_prefix <- function(p) {
  x <- storage_list(sprintf("%s/%s/", root, p), base = base, via = "host")[, c("key", "size", "etag")]
  x$key <- sub(sprintf("^%s/", root), "", x$key); x$etag <- gsub('"', "", x$etag); x
}
live <- do.call(rbind, lapply(prefixes, list_prefix))
# generated pages (index.html from publish_storage_index.qmd) share these prefixes but are not store objects: list, never flag
is_obj  <- grepl("/[0-9a-f]{16}\\.(tif|pmtiles)$", live$key)
ignored <- live$key[!is_obj]; live <- live[is_obj, ]
if (length(ignored)) cat(sprintf("ignored (not store objects): %s\n", paste(ignored, collapse = ", ")))
cat(sprintf("catalog rows under %s: %d | objects listed: %d\n", paste(prefixes, collapse = ", "), nrow(cat_), nrow(live)))

missing    <- setdiff(cat_$key, live$key)
unexpected <- setdiff(live$key, cat_$key)
j <- merge(cat_[, c("key", "bytes", "md5")], live, by = "key")
size_bad <- j$key[j$bytes != j$size]
md5_bad  <- j$key[!grepl("-", j$etag, fixed = TRUE) & !is.na(j$md5) & j$md5 != j$etag]
cat(sprintf("missing from the bucket: %d | unexpected in the bucket: %d | size differs: %d | single-part ETag != md5: %d\n",
            length(missing), length(unexpected), length(size_bad), length(md5_bad)))
if (!is.null(write_missing)) { writeLines(missing, write_missing); cat(sprintf("wrote %d missing key(s) to %s\n", length(missing), write_missing)) }
show <- function(label, x) if (length(x)) cat(sprintf("  %s (first 5): %s\n", label, paste(utils::head(x, 5), collapse = ", ")))
show("missing", missing); show("unexpected", unexpected); show("size differs", size_bad); show("md5 differs", md5_bad)

# anonymous HEAD of a random sample: the object is publicly readable and carries the content type the clients expect
set.seed(20261001)
smp <- cat_$key[seq_len(nrow(cat_)) %in% sample.int(nrow(cat_), min(n_sample, nrow(cat_)))]
head1 <- function(k) {
  Sys.sleep(0.07)                                   # under the host's anonymous rate tier
  h <- system2("curl", c("-sI", "-m", "20", shQuote(sprintf("%s/%s/%s", base, root, k))), stdout = TRUE, stderr = FALSE)
  c(code = sub("^HTTP/[0-9.]+ ([0-9]+).*$", "\\1", trimws(h[1])), type = tolower(sub("^[Cc]ontent-[Tt]ype: *", "", trimws(grep("^[Cc]ontent-[Tt]ype", h, value = TRUE)[1]))))
}
hd <- t(vapply(smp, head1, c(code = "", type = "")))
# a .pmtiles is application/vnd.pmtiles when om-publish wrote it and binary/octet-stream when the mirror copied it from AWS
type_ok  <- ifelse(grepl("\\.tif$", smp), hd[, "type"] == "image/tiff", hd[, "type"] %in% c("application/vnd.pmtiles", "binary/octet-stream"))
bad_head <- smp[hd[, "code"] != "200" | !type_ok]
cat(sprintf("anonymous HEAD sample: %d keys | not 200 / wrong content type: %d\n", length(smp), length(bad_head)))
show("bad HEAD", bad_head)

ok <- !length(missing) && !length(unexpected) && !length(size_bad) && !length(md5_bad) && !length(bad_head)
cat(if (ok) "VERIFIED: the store prefixes match the catalog\n" else "DIFFERENCES FOUND: the store prefixes do not match the catalog\n")
quit(status = if (ok) 0L else 1L)
