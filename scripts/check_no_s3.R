#!/usr/bin/env Rscript
# check_no_s3.R: fail when executed code of this repo names the retired AWS store or calls the AWS CLI -- READ ONLY.
#
#   Rscript scripts/check_no_s3.R             # exit 0: clean; exit 1: prints every offending line
#   Rscript scripts/check_no_s3.R --list      # also prints the allowed lines, by allow-list entry
#   Rscript scripts/check_no_s3.R --selftest  # the rules below against fixtures (no repo file is read)
#
# The store is R2, read at https://storage.oceanmetrics.io (libs/paths.R: store_base, atlas_http) and written through
# om-publish (libs/om_publish.R). The AWS bucket it lived in is retired (2026-12) and will be deleted, so a line that
# still reads, lists, writes or deletes there is a line that breaks on that day. This check keeps them out.
#
# WHAT IS SCANNED: tracked *.R *.qmd *.Rmd *.sh *.py *.js *.mjs and the hand-written page _output/query.html, outside
# old/, docs/, tests/, data/, the rendered _output/ and the test scripts (scripts/test_*.R; this file). In a notebook
# only the CODE CHUNKS count (prose may tell the history). A comment is not code: whole-line comments and trailing
# ` # ...` comments are dropped before matching.
#
# WHAT IS A HIT (RULES):
#   bucket    the retired bucket by name                      oceanmetrics.io-public
#   aws-host  any AWS S3 host                                 *.amazonaws.com
#   aws-cli   the AWS CLI or SDK                              aws s3 ..., aws s3api ..., system2("aws", ...), boto3
# An `s3://` URI alone is not a hit: libs/paths.R spells the atlas KEY ROOT as an s3:// URI of the R2 bucket.
#
# THE ALLOW-LIST (ALLOW below) is the complete set of deliberate exceptions. Each entry says why the lines stay and
# when the entry goes. An entry that no longer matches any line FAILS the check too, so the list cannot rot.
args <- commandArgs(TRUE)

RULES <- c(
  bucket     = "oceanmetrics\\.io-public",
  `aws-host` = "amazonaws\\.com",
  `aws-cli`  = "\\baws\\s+s3(api)?\\b|[\"']aws[\"']|\\bboto3\\b")

# file: regex on the repo-relative path; line: regex the offending line must also match ("" = any line of the file)
ALLOW <- list(
  list(id = "obis-open-data",
       file = "^(scripts/og/|scripts/obis_range_constraint/|explore_obis-sdm\\.qmd$|compare_aquax_examples\\.qmd$|sdm_occ_validation\\.qmd$)",
       line = "obis-(maps|products|open-data)|--no-sign-request",
       why  = "another organisation's public bucket (OBIS open data on AWS), read anonymously. Not our store.",
       goes = "never, unless OBIS moves"),
  list(id = "s3-leg-credential-check",
       file = "^libs/om_publish\\.R$", line = "OM_AWS",
       why  = "om_publish_ready() checks the AWS credential only while S3 is still a publish target (OM_STORE unset = both).",
       goes = "when the default becomes OM_STORE=r2 and the S3 leg is removed from om-publish"),
  list(id = "host-parity-gate",
       file = "^scripts/storage_parity\\.R$", line = "",
       why  = "the R2 migration's step-1 gate: it compares the AWS origin with the storage host, so it must name both.",
       goes = "when the AWS bucket is deleted (delete the script; repoint_storage_host.qmd already skips it under OM_STORE=r2)"),
  list(id = "repoint-from-host",
       file = "^repoint_(storage_host|leftovers)\\.qmd$", line = "REPOINT_FROM|from_s3",
       why  = "the repoint notebooks rewrite the AWS origin OUT of published objects: the host they search for is their input.",
       goes = "when no published object names the origin (repoint_leftovers.qmd dry run reports 0) and the bucket is deleted"),
  list(id = "egress-report-user-agents",
       file = "^scripts/egress_report\\.R$", line = "aws-cli\\|botocore",
       why  = "a regular expression that CLASSIFIES user agents found in access logs (who downloads the atlas with the AWS CLI); it calls nothing.",
       goes = "never (it is not a call); the report's AWS access-log input goes when the log bucket does"),
  list(id = "asset-store-migration-2026-10",
       file = "^(stage_asset_store\\.qmd|scripts/store_copy\\.py|scripts/native_store_map\\.R)$", line = "",
       why  = "the one-off move of every release into the content-addressed store (2026-10): server-side copies INSIDE the AWS bucket. Executed; kept as the record of how the store was built; cannot run against R2 and is never run again.",
       goes = "to old/ when the AWS bucket is deleted"))

# ---- the scan ----------------------------------------------------------------------------------------------
is_scanned <- function(f)
  (grepl("\\.(R|r|qmd|Rmd|sh|py|js|mjs)$", f) | f == "_output/query.html") &
  !grepl("(^|/)(old|docs|tests|data|_output|node_modules)/", sub("^_output/query\\.html$", "query.html", f)) &
  !grepl("^scripts/(test_[^/]*\\.R|check_no_s3\\.R)$", f) & !grepl("(^|/)test_[^/]*\\.R$", f)

# drop a trailing comment: a `#` (or `//` in js/html) after whitespace, outside quotes (quotes counted naively, which
# is right for every line of this repo that the rules can match)
strip_comment <- function(x, mark = "#") {
  vapply(x, function(l) {
    pos <- gregexpr(if (mark == "#") "(^|\\s)#" else "(^|\\s)//", l)[[1]]
    for (p in pos[pos > 0]) {
      head <- substr(l, 1, p)
      if (lengths(regmatches(head, gregexpr('"', head, fixed = TRUE))) %% 2 == 0 &&
          lengths(regmatches(head, gregexpr("'", head, fixed = TRUE))) %% 2 == 0) return(substr(l, 1, p - (p > 1) * 0))
    }
    l }, "", USE.NAMES = FALSE)
}

# the code lines of a file: data frame n (line number), text (comment-free)
code_lines <- function(f, lines = readLines(f, warn = FALSE)) {
  n <- seq_along(lines); keep <- rep(TRUE, length(lines)); mark <- "#"
  if (grepl("\\.(qmd|Rmd)$", f)) {                       # only executable chunks: ```{r} ```{bash} ```{python} ... until ```
    fence <- grepl("^\\s*```", lines); open <- grepl("^\\s*```\\{(r|bash|sh|python|ojs)\\b", lines)
    inside <- FALSE; keep[] <- FALSE
    for (i in n) { if (fence[i]) { inside <- !inside && open[i]; next }; keep[i] <- inside }
  } else if (grepl("\\.(js|mjs|html)$", f)) mark <- "//"
  txt <- lines[keep]; num <- n[keep]
  whole <- grepl(if (mark == "#") "^\\s*#" else "^\\s*(//|\\*|/\\*|<!--)", txt)
  data.frame(n = num[!whole], text = strip_comment(txt[!whole], mark), stringsAsFactors = FALSE)
}

scan <- function(files, read = function(f) readLines(f, warn = FALSE)) {
  hits <- lapply(files, function(f) {
    cl <- code_lines(f, read(f)); if (!nrow(cl)) return(NULL)
    r  <- lapply(names(RULES), function(k) { i <- grepl(RULES[[k]], cl$text, perl = TRUE); if (any(i)) data.frame(file = f, n = cl$n[i], rule = k, text = trimws(cl$text[i]), stringsAsFactors = FALSE) })
    do.call(rbind, r) })
  h <- do.call(rbind, hits)
  if (is.null(h)) return(data.frame(file = character(), n = integer(), rule = character(), text = character(), allow = character()))
  h <- h[order(h$file, h$n, h$rule), ]
  h$allow <- vapply(seq_len(nrow(h)), function(i) { for (a in ALLOW) if (grepl(a$file, h$file[i]) && (a$line == "" || grepl(a$line, h$text[i]))) return(a$id); NA_character_ }, "")
  rownames(h) <- NULL; h
}

# ---- selftest ------------------------------------------------------------------------------------------------
if ("--selftest" %in% args) {
  fx <- list(
    `a.R` = c('x <- "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public/marine-atlas"   # both rules',
              '# aws s3 ls s3://oceanmetrics.io-public/   <- a comment is not code',
              'system2("aws", c("s3", "rm", k))',
              's3_atlas <- "s3://oceanmetrics-io-public-enam/marine-atlas"   # the R2 key root: not a hit',
              'y <- 1   # was s3://oceanmetrics.io-public',
              'col <- "#fff"; z <- "oceanmetrics.io-public"'),
    `n.qmd` = c("The data lived at `s3://oceanmetrics.io-public/` (prose: not code).", "```{r}", 'u <- "https://x.s3.amazonaws.com/k"', "```",
                "```{mermaid}", "a --> s3[[oceanmetrics.io-public]]", "```", "```{bash}", "aws s3api put-bucket-cors --bucket b", "```"),
    `scripts/og/fetch.sh` = c('aws s3 cp --no-sign-request "$S3/$f" .', 'aws s3 cp s3://mine/x .'),
    `old/x.R` = 'system2("aws", "s3")', `scripts/test_x.R` = 'u <- "amazonaws.com"', `_output/query.html` = 'const BASE = "https://s3.us-east-1.amazonaws.com/b";  // old',
    `scripts/store_copy.py` = "import boto3", `libs/om_publish.R` = 'system2(Sys.getenv("OM_AWS", "aws"), c("sts"))')
  fs <- names(fx)[is_scanned(names(fx))]
  stopifnot(identical(sort(fs), sort(c("a.R", "n.qmd", "scripts/og/fetch.sh", "_output/query.html", "scripts/store_copy.py", "libs/om_publish.R"))))
  h <- scan(fs, read = function(f) fx[[f]])
  got <- paste(h$file, h$n, h$rule, ifelse(is.na(h$allow), "-", h$allow))
  want <- c("_output/query.html 1 aws-host -", "a.R 1 aws-host -", "a.R 1 bucket -", "a.R 3 aws-cli -", "a.R 6 bucket -",
            "libs/om_publish.R 1 aws-cli s3-leg-credential-check", "n.qmd 3 aws-host -", "n.qmd 9 aws-cli -",
            "scripts/og/fetch.sh 1 aws-cli obis-open-data", "scripts/og/fetch.sh 2 aws-cli -", "scripts/store_copy.py 1 aws-cli asset-store-migration-2026-10")
  if (!identical(sort(got), sort(want))) { cat("selftest FAILED\n got:\n", paste("  ", sort(got), collapse = "\n"), "\n want:\n", paste("  ", sort(want), collapse = "\n"), "\n"); quit(status = 1) }
  cat("check_no_s3.R selftest: 11 fixture lines classified as expected\n"); quit(status = 0)
}

# ---- run -----------------------------------------------------------------------------------------------------
root <- tryCatch(here::here(), error = function(e) getwd()); setwd(root)
files <- system2("git", c("ls-files"), stdout = TRUE)
if (!length(files)) files <- list.files(".", recursive = TRUE)          # not a git checkout (a copy): every file under it
files <- files[is_scanned(files) & file.exists(files)]
h <- scan(files)
bad  <- h[is.na(h$allow), ]; ok <- h[!is.na(h$allow), ]
used <- vapply(ALLOW, function(a) sum(ok$allow == a$id), numeric(1)); names(used) <- vapply(ALLOW, `[[`, "", "id")
cat(sprintf("check_no_s3: %d files scanned | %d line(s) name the retired AWS store or call the AWS CLI | %d allowed by %d allow-list entries | %d NOT allowed\n",
            length(files), nrow(h), nrow(ok), sum(used > 0), nrow(bad)))
for (a in ALLOW) {
  cat(sprintf("  allow %-30s %3d line(s) in %d file(s) | goes: %s\n", a$id, used[[a$id]], length(unique(ok$file[ok$allow == a$id])), a$goes))
  if ("--list" %in% args) { cat(sprintf("        why: %s\n", a$why)); o <- ok[ok$allow == a$id, ]; if (nrow(o)) cat(sprintf("        %s:%d [%s] %s\n", o$file, o$n, o$rule, substr(o$text, 1, 140)), sep = "") }
}
stale <- names(used)[used == 0]
if (nrow(bad)) { cat("\nNOT ALLOWED (fix the line: read through store_base / atlas_http, write through om_publish(), delete through store_delete()):\n")
  cat(sprintf("  %s:%d [%s] %s\n", bad$file, bad$n, bad$rule, substr(bad$text, 1, 160)), sep = "") }
if (length(stale)) cat(sprintf("\nSTALE allow-list entr%s (matches no line any more; remove from ALLOW): %s\n", if (length(stale) == 1) "y" else "ies", paste(stale, collapse = ", ")))
if (nrow(bad) || length(stale)) quit(status = 1)
cat("check_no_s3: PASS\n")
