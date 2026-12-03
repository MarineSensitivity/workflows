# test_r2_only.R -- fixture assertions for the "R2 is the only store" helpers (2026-12):
#   libs/om_publish.R    the OM_STORE switch (om_store, om_publish_args, om_publish, om_publish_ready)
#   libs/store_delete.R  deletes act on R2 through the rclone wrapper, dry by default, refused without the remote
#   libs/server_pull.R   the server mirrors published tables from the storage host
#   libs/repoint.R       the host rewrites of JSON, Parquet and DuckDB views
#   libs/paths.R         the store is named once, and it is the storage host
#
#   Rscript scripts/test_r2_only.R        (from workflows/; no network, no store; writes only to tempdir())
#
# every runner is a fake: nothing here can publish, delete or reach a bucket. stops on the first failed expectation.
suppressMessages({library(testthat); library(DBI); library(duckdb); library(jsonlite)})
source(here::here("libs/om_publish.R")); source(here::here("libs/store_delete.R"))
source(here::here("libs/server_pull.R")); source(here::here("libs/repoint.R"))
tmp <- file.path(tempdir(), "test_r2_only"); unlink(tmp, recursive = TRUE); dir.create(tmp)
with_env <- function(vars, code) { old <- Sys.getenv(names(vars), unset = NA, names = TRUE)
  on.exit({ for (n in names(old)) if (is.na(old[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, as.list(old[n])) })
  for (n in names(vars)) if (is.na(vars[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, as.list(vars[n]))
  force(code) }
fake_run <- function(out = character(), status = 0L) { calls <- list()
  list(run = function(bin, args) { calls[[length(calls) + 1]] <<- list(bin = bin, args = args)
         if (status != 0L) structure(out, status = status) else out },
       calls = function() calls) }

# ---- libs/om_publish.R: the one switch -----------------------------------------------------------------
test_that("om_store(): unset is both (the default is NOT changed yet), r2 is R2 only, s3 alone and junk are refused", {
  with_env(c(OM_STORE = NA), expect_identical(om_store(), "both"))
  with_env(c(OM_STORE = ""), expect_identical(om_store(), "both"))
  with_env(c(OM_STORE = "r2"), expect_identical(om_store(), "r2"))
  with_env(c(OM_STORE = " R2 "), expect_identical(om_store(), "r2"))
  with_env(c(OM_STORE = "s3"), expect_error(om_store(), "R2 is the store"))
  with_env(c(OM_STORE = "aws"), expect_error(om_store(), "both or r2"))
  expect_identical(om_store_label("r2"), "R2"); expect_identical(om_store_label("both"), "R2 then S3")
})

test_that("OM_STORE=r2 puts --only-r2 on EVERY publish (the S3 leg is skipped); unset adds nothing", {
  a_r2   <- om_publish_args("/d", "marine-atlas/v11/tables", store = "r2")
  a_both <- om_publish_args("/d", "marine-atlas/v11/tables", store = "both")
  expect_identical(a_r2,   c("--dry-run", "--only-r2", shQuote("/d"), shQuote("marine-atlas/v11/tables")))
  expect_identical(a_both, c("--dry-run", shQuote("/d"), shQuote("marine-atlas/v11/tables")))
  expect_false(any(grepl("only-s3", c(a_r2, a_both))))
  full <- om_publish_args("/f.json", "marine-atlas/v11", really = TRUE, keep_history = TRUE, as = "manifest.json",
                          cache_control = "no-cache", last = "boot.json", store = "r2")
  expect_identical(full[1:3], c("--really", "--only-r2", "--keep-history"))
  expect_true(all(c("--as", shQuote("manifest.json"), "--cache-control", shQuote("no-cache"), "--last", shQuote("boot.json")) %in% full))
  with_env(c(OM_STORE = "r2"), expect_true("--only-r2" %in% om_publish_args("/d", "p")))     # the environment is the default
  with_env(c(OM_STORE = NA),   expect_false("--only-r2" %in% om_publish_args("/d", "p")))
})

test_that("om_publish() runs the publisher with those arguments, dry by default, and reports the store", {
  f <- file.path(tmp, "a.json"); writeLines("{}", f)
  with_env(c(OM_PUBLISH = f, OM_STORE = "r2"), {             # any existing file stands in for the publisher: the runner is fake
    r <- fake_run("om-publish: 1 files from a.json -> marine-atlas/x/ on r2 (dry run; --really to upload)")
    out <- suppressMessages(capture.output(res <- om_publish(f, "s3://any-bucket/marine-atlas/x/", run = r$run)))
    expect_identical(r$calls()[[1]]$args, c("--dry-run", "--only-r2", shQuote(f), shQuote("marine-atlas/x")))
    expect_identical(attr(res, "store"), "r2"); expect_false(attr(res, "really"))
  })
  with_env(c(OM_PUBLISH = f, OM_STORE = NA), {
    r <- fake_run("ok"); capture.output(res <- om_publish(f, "marine-atlas/x", really = TRUE, run = r$run))
    expect_identical(r$calls()[[1]]$args, c("--really", shQuote(f), shQuote("marine-atlas/x")))
    expect_identical(attr(res, "store"), "both")
    r3 <- fake_run("imm", status = 3L); expect_error(capture.output(om_publish(f, "marine-atlas/x", run = r3$run)), "exit 3")
    r1 <- fake_run("boom", status = 1L); expect_error(capture.output(om_publish(f, "marine-atlas/x", run = r1$run)), "failed \\(exit 1\\)")
  })
})

test_that("om_publish_ready(store = 'r2') needs no AWS credential: OM_AWS is never run", {
  rc <- file.path(tmp, "rclone-r2.sh"); writeLines("#!/bin/sh", rc)
  marker <- file.path(tmp, "aws_was_called")
  aws <- file.path(tmp, "fake_aws.sh"); writeLines(c("#!/bin/sh", sprintf("touch '%s'", marker), "exit 1"), aws); Sys.chmod(aws, "0755")
  pub <- file.path(tmp, "om-publish.sh"); writeLines("#!/bin/sh", pub)
  with_env(c(OM_RCLONE = rc, OM_AWS = aws, OM_PUBLISH = pub), {
    expect_true(isTRUE(as.logical(om_publish_ready("r2")))); expect_false(file.exists(marker))
    ok <- om_publish_ready("both")                            # while S3 is a target its credential is checked (and fails here)
    expect_false(as.logical(ok)); expect_true(file.exists(marker)); expect_match(attr(ok, "why"), "aws credentials")
  })
  with_env(c(OM_RCLONE = file.path(tmp, "none.sh"), OM_PUBLISH = pub), expect_match(attr(om_publish_ready("r2"), "why"), "rclone wrapper"))
})

# ---- libs/store_delete.R ---------------------------------------------------------------------------------
test_that("store_delete(): DRY RUN by default, R2 only, exact keys from a list file, `delete` and nothing else", {
  rc <- file.path(tmp, "rclone-r2.sh"); writeLines("#!/bin/sh", rc)
  with_env(c(OM_RCLONE = rc, STORE_DELETE_S3 = NA, OM_R2_BUCKET = NA, OM_S3_BUCKET = NA), {
    keys <- c("marine-atlas/cog/usa05/aaaaaaaaaaaaaaaa.tif", "marine-atlas/native/am/bbbbbbbbbbbbbbbb.tif")
    listed <- NULL
    run <- function(bin, args) { listed <<- readLines(gsub("'", "", args[which(args == "--files-from-raw") + 1])); r$run(bin, args) }
    r <- fake_run(c("2026/12/03 NOTICE: marine-atlas/cog/usa05/aaaaaaaaaaaaaaaa.tif: Skipped delete as --dry-run is set (size 1)",
                    "2026/12/03 NOTICE: marine-atlas/native/am/bbbbbbbbbbbbbbbb.tif: Skipped delete as --dry-run is set (size 2)"))
    capture.output(d <- store_delete(keys = keys, run = run))
    a <- r$calls()[[1]]$args
    expect_identical(length(r$calls()), 1L)                                    # one remote: R2. no S3 leg
    expect_identical(a[1:2], c("delete", shQuote("r2:oceanmetrics-io-public-enam")))
    expect_true("--dry-run" %in% a); expect_true("--no-traverse" %in% a)
    expect_false(any(c("purge", "sync", "--rmdirs") %in% a))
    expect_identical(listed, keys)
    expect_identical(d, data.frame(store = "r2", remote = "r2:oceanmetrics-io-public-enam", n = 2L, really = FALSE))
    r2 <- fake_run("2026/12/03 INFO  : marine-atlas/cog/usa05/aaaaaaaaaaaaaaaa.tif: Deleted")
    capture.output(d2 <- store_delete(keys = keys[1], really = TRUE, run = r2$run))
    expect_false("--dry-run" %in% r2$calls()[[1]]$args); expect_identical(d2$n, 1L); expect_true(d2$really)
  })
})

test_that("store_delete(): a prefix with excludes; exit 3 (no such prefix) is nothing to delete; another failure stops", {
  rc <- file.path(tmp, "rclone-r2.sh")
  with_env(c(OM_RCLONE = rc, STORE_DELETE_S3 = NA), {
    r <- fake_run(character())
    capture.output(store_delete(prefix = "marine-atlas/v8/native/", exclude = "gm/**", run = r$run))
    expect_identical(r$calls()[[1]]$args, c("delete", shQuote("r2:oceanmetrics-io-public-enam/marine-atlas/v8/native"),
                                            "--exclude", shQuote("gm/**"), "--stats", "0", "-v", "--dry-run"))
    capture.output(d <- store_delete(prefix = "marine-atlas/v8/native", run = fake_run("directory not found", 3L)$run)); expect_identical(d$n, 0L)
    expect_error(store_delete(prefix = "marine-atlas/v8/native", run = fake_run("AccessDenied", 1L)$run), "rclone delete failed on r2:.*exit 1")
  })
})

test_that("store_delete() REFUSES: no R2 remote, keys outside the atlas root, _history, the root, both or neither target", {
  rc <- file.path(tmp, "rclone-r2.sh"); r <- fake_run()
  with_env(c(OM_RCLONE = file.path(tmp, "no-such-wrapper.sh")), {
    expect_error(store_delete(keys = "marine-atlas/cog/usa05/a.tif", run = r$run), "refused.*rclone wrapper.*missing")
    expect_false(as.logical(store_delete_ready()))
  })
  with_env(c(OM_RCLONE = rc, STORE_DELETE_S3 = NA), {
    for (bad in c("obis-h3/v1/x.parquet", "marine-atlas/../x", "/marine-atlas/x/y", "marine-atlas/_history/2026-12-01/x", "marine-atlas", "marine-atlas//x"))
      expect_error(store_delete(keys = bad, run = r$run), "refused|non-empty", info = bad)
    expect_error(store_delete(prefix = "marine-atlas/v8", run = r$run), "not the atlas root's first level")
    expect_error(store_delete(prefix = "marine-atlas/v8/native/../..", run = r$run), "refused")
    expect_error(store_delete(keys = "marine-atlas/a/b", prefix = "marine-atlas/a/b", run = r$run), "exactly one")
    expect_error(store_delete(run = r$run), "exactly one")
  })
  expect_identical(length(r$calls()), 0L)                                      # no refused call reached the runner
})

test_that("the retired AWS bucket is deleted from only behind STORE_DELETE_S3=1 with its name given, R2 first, via the wrapper", {
  rc <- file.path(tmp, "rclone-r2.sh")
  with_env(c(OM_RCLONE = rc, STORE_DELETE_S3 = NA, OM_S3_BUCKET = "some-bucket"), expect_identical(names(store_delete_remotes()), "r2"))   # the name alone opts nothing in
  with_env(c(OM_RCLONE = rc, STORE_DELETE_S3 = "1", OM_S3_BUCKET = NA), expect_error(store_delete_remotes(), "needs OM_S3_BUCKET"))
  with_env(c(OM_RCLONE = rc, STORE_DELETE_S3 = "1", OM_S3_BUCKET = "retired-bucket"), {
    r <- fake_run(); capture.output(d <- store_delete(prefix = "marine-atlas/v8/native", run = r$run))
    expect_identical(d$store, c("r2", "s3"))
    expect_identical(vapply(r$calls(), function(x) x$args[2], ""), c(shQuote("r2:oceanmetrics-io-public-enam/marine-atlas/v8/native"), shQuote("s3:retired-bucket/marine-atlas/v8/native")))
    expect_true(all(vapply(r$calls(), function(x) x$bin, "") == rc))           # the rclone wrapper both times: never the AWS CLI
  })
})

test_that("store_size() reads rclone size --json; a missing prefix is 0 / 0", {
  rc <- file.path(tmp, "rclone-r2.sh")
  with_env(c(OM_RCLONE = rc), {
    r <- fake_run('{"count":12,"bytes":3400,"sizeless":0}')
    expect_identical(store_size("marine-atlas/v8/native", run = r$run), c(n = 12, bytes = 3400))
    expect_identical(r$calls()[[1]]$args, c("size", "--json", shQuote("r2:oceanmetrics-io-public-enam/marine-atlas/v8/native")))
    expect_identical(store_size("marine-atlas/v0/native", run = fake_run("x", 3L)$run), c(n = 0, bytes = 0))
  })
})

# ---- libs/server_pull.R ----------------------------------------------------------------------------------
test_that("server_pull_cmd(): curl from the storage host to .new, size check, atomic mv, stale tables removed, one marker", {
  cmd <- server_pull_cmd("https://storage.oceanmetrics.io/marine-atlas/v11/tables/", c("zone.parquet", "taxon.parquet"), c(120, 4e9),
                         "/share/data/big/v11/tables", ok = "TABLES_OK")
  expect_identical(cmd, paste0(
    "set -e; mkdir -p /share/data/big/v11/tables; ",
    "curl -sSf --retry 5 --retry-delay 5 -o /share/data/big/v11/tables/zone.parquet.new 'https://storage.oceanmetrics.io/marine-atlas/v11/tables/zone.parquet'; ",
    "test \"$(stat -c %s /share/data/big/v11/tables/zone.parquet.new)\" = 120 || { echo \"SIZE_MISMATCH zone.parquet\" >&2; rm -f /share/data/big/v11/tables/zone.parquet.new; exit 1; }; ",
    "mv -f /share/data/big/v11/tables/zone.parquet.new /share/data/big/v11/tables/zone.parquet; ",
    "curl -sSf --retry 5 --retry-delay 5 -o /share/data/big/v11/tables/taxon.parquet.new 'https://storage.oceanmetrics.io/marine-atlas/v11/tables/taxon.parquet'; ",
    "test \"$(stat -c %s /share/data/big/v11/tables/taxon.parquet.new)\" = 4000000000 || { echo \"SIZE_MISMATCH taxon.parquet\" >&2; rm -f /share/data/big/v11/tables/taxon.parquet.new; exit 1; }; ",
    "mv -f /share/data/big/v11/tables/taxon.parquet.new /share/data/big/v11/tables/taxon.parquet; ",
    "find /share/data/big/v11/tables -maxdepth 1 -type f -name '*.parquet' ! -name 'zone.parquet' ! -name 'taxon.parquet' -delete; ",
    "echo TABLES_OK 2"))
  expect_false(grepl("aws|s3://|amazonaws", cmd))
  expect_error(server_pull_cmd("http://insecure/x", "a.parquet", 1, "/d"), "https")
  expect_error(server_pull_cmd("https://h/x", "a.parquet; rm -rf /", 1, "/d"), "file names")
  expect_error(server_pull_cmd("https://h/x", "../a.parquet", 1, "/d"), "file names")
  expect_error(server_pull_cmd("https://h/x", c("a.parquet", "a.parquet"), c(1, 1), "/d"), "unique")
  expect_error(server_pull_cmd("https://h/x", "a.parquet", 0, "/d"), "size")
  expect_error(server_pull_cmd("https://h/x", "a.parquet", 1, "relative/dir"), "absolute")
  expect_error(server_pull_cmd("https://h/x", "a.parquet", 1, "/share/../etc"), "absolute")
})

test_that("the pull command really mirrors a folder: sizes verified, a stale table removed, a wrong size leaves the old file", {
  skip_if(Sys.which("curl") == "", "no curl")
  src <- file.path(tmp, "pub"); dst <- file.path(tmp, "srv"); dir.create(src); dir.create(dst)
  writeBin(as.raw(1:10), file.path(src, "a.parquet")); writeBin(as.raw(1:7), file.path(src, "b.parquet"))
  writeLines("stale", file.path(dst, "old.parquet")); writeLines("keep", file.path(dst, "notes.txt")); writeLines("previous", file.path(dst, "a.parquet"))
  # the command is built for the server (https, GNU stat): here the same text runs against file:// with this OS's stat
  local_cmd <- function(sizes) {
    cmd <- server_pull_cmd("https://h/t", c("a.parquet", "b.parquet"), sizes, dst)
    cmd <- gsub("'https://h/t/", paste0("'file://", src, "/"), cmd, fixed = TRUE)
    if (Sys.info()[["sysname"]] == "Darwin") cmd <- gsub("stat -c %s", "stat -f %z", cmd, fixed = TRUE)
    cmd }
  out <- suppressWarnings(system2("sh", c("-c", shQuote(local_cmd(c(10, 99)))), stdout = TRUE, stderr = TRUE))
  expect_false(any(grepl("PULL_OK", out))); expect_true(any(grepl("SIZE_MISMATCH b.parquet", out)))
  expect_true(file.exists(file.path(dst, "old.parquet")))                      # the stale sweep never ran
  expect_false(file.exists(file.path(dst, "b.parquet.new")))
  out <- system2("sh", c("-c", shQuote(local_cmd(c(10, 7)))), stdout = TRUE, stderr = TRUE)
  expect_identical(utils::tail(out, 1), "PULL_OK 2")
  expect_identical(sort(list.files(dst)), c("a.parquet", "b.parquet", "notes.txt"))
  expect_identical(file.size(file.path(dst, c("a.parquet", "b.parquet"))), c(10, 7))
})

# ---- libs/repoint.R --------------------------------------------------------------------------------------
OLD <- "https://old.example/bucket"; NEW <- "https://new.example"
test_that("repoint_json(): only `<from>/` is rewritten, the count is exact, the result parses, a clean file is a byte copy", {
  src <- file.path(tmp, "item.json"); dst <- file.path(tmp, "out", "item.json")
  writeLines(c('{"assets": {"a": {"href": "https://old.example/bucket/marine-atlas/v7/a.tif"},',
               '  "b": {"href": "https://old.example/bucket/x.parquet", "alt": "https://old.example/bucket-other/y"}},',
               '  "self": "https://file.example/stac/v7/item.json"}'), src)
  expect_identical(repoint_json(src, dst, OLD, NEW), 2L)
  j <- fromJSON(dst)
  expect_identical(j$assets$a$href, "https://new.example/marine-atlas/v7/a.tif")
  expect_identical(j$assets$b$alt, "https://old.example/bucket-other/y")       # a host that only STARTS like the old one is left alone
  expect_identical(repoint_json(dst, file.path(tmp, "out", "again.json"), OLD, NEW), 0L)
  expect_identical(unname(tools::md5sum(dst)), unname(tools::md5sum(file.path(tmp, "out", "again.json"))))
  bad <- file.path(tmp, "bad.json"); writeLines('{"href": "https://old.example/bucket/a.tif"', bad)
  expect_error(repoint_json(bad, file.path(tmp, "out", "bad.json"), OLD, NEW))                # not JSON: nothing is written
  expect_false(file.exists(file.path(tmp, "out", "bad.json")))
  expect_error(repoint_json(src, dst, OLD, OLD), "differ")
})

test_that("REGRESSION: a URL percent-encoded inside another URL's query is rewritten too (the tile links of a STAC item)", {
  src <- file.path(tmp, "enc.json"); dst <- file.path(tmp, "out", "enc.json")
  writeLines(c('{"links": [{"href": "https://tiles.example/cog/tilejson.json?url=https%3A%2F%2Fold.example%2Fbucket%2Fmarine-atlas%2Fcog%2Fa.tif&colormap_name=x"},',
               '  {"href": "https://tiles.example/t?url=https%3a%2f%2fold.example%2fbucket%2fb.tif"}, {"href": "https://old.example/bucket/c.tif"}]}'), src)
  expect_identical(repoint_n(readLines(src), OLD), 3)
  expect_identical(repoint_json(src, dst, OLD, NEW), 3L)
  h <- vapply(fromJSON(dst, simplifyVector = FALSE)$links, `[[`, "", "href")
  expect_identical(h, c("https://tiles.example/cog/tilejson.json?url=https%3A%2F%2Fnew.example%2Fmarine-atlas%2Fcog%2Fa.tif&colormap_name=x",
                        "https://tiles.example/t?url=https%3a%2f%2fnew.example%2fb.tif", "https://new.example/c.tif"))
  expect_false(any(grepl("old.example", readLines(dst), fixed = TRUE)))
  # a spelling the rewrite does not know (the old host without a scheme, in a path) is an ERROR, never a silent leftover
  odd <- file.path(tmp, "odd.json"); writeLines('{"href": "https://proxy.example/fetch/old.example/bucket/a.tif"}', odd)
  expect_error(repoint_json(odd, file.path(tmp, "out", "odd.json"), OLD, NEW), "spelling")
  # the same in a table: the encoded column is rewritten, and a struct field that names the old host stops the rewrite
  con <- dbConnect(duckdb()); pq <- file.path(tmp, "enc.parquet")
  dbExecute(con, sprintf("COPY (SELECT 'https://tiles.example/t?url=https%%3A%%2F%%2Fold.example%%2Fbucket%%2Fa.tif' AS tile, 'https://old.example/bucket/a.tif' AS url) TO '%s' (FORMAT PARQUET)", pq))
  r <- repoint_parquet(pq, file.path(tmp, "out", "enc.parquet"), OLD, NEW)
  expect_identical(r$cols, c(tile = 1L, url = 1L))
  expect_identical(dbGetQuery(con, sprintf("SELECT tile FROM read_parquet('%s')", file.path(tmp, "out", "enc.parquet")))$tile, "https://tiles.example/t?url=https%3A%2F%2Fnew.example%2Fa.tif")
  st <- file.path(tmp, "struct.parquet")
  dbExecute(con, sprintf("COPY (SELECT 'https://old.example/bucket/a.tif' AS url, {'href': 'https://old.example/bucket/b.tif'} AS link) TO '%s' (FORMAT PARQUET)", st))
  expect_error(repoint_parquet(st, file.path(tmp, "out", "struct.parquet"), OLD, NEW), "no old-host URL left")
  dbDisconnect(con, shutdown = TRUE)
})

test_that("repoint_parquet(): every VARCHAR column that names the host, nothing else; rows, columns, order and codec kept", {
  con <- dbConnect(duckdb()); src <- file.path(tmp, "t.parquet"); dst <- file.path(tmp, "out", "t.parquet")
  dbExecute(con, sprintf("COPY (SELECT * FROM (VALUES
      (1, 'https://old.example/bucket/marine-atlas/cog/a.tif', 'marine-atlas/cog_3857/a.tif', 'https://old.example/bucket/x', [1.5, 2.5], {'min': 0.0, 'max': 1.0}),
      (2, 'https://old.example/bucket/marine-atlas/cog/b.tif', 'marine-atlas/cog_3857/b.tif', NULL,                         [3.0],      {'min': 2.0, 'max': 9.0}),
      (2, 'https://old.example/bucket/marine-atlas/cog/b.tif', 'marine-atlas/cog_3857/b.tif', NULL,                         [3.0],      {'min': 2.0, 'max': 9.0}),
      (3, 'https://elsewhere.example/c.tif',                   'marine-atlas/cog_3857/c.tif', 'https://old.example/bucket-other/z', [],  {'min': 0.0, 'max': 0.0})
    ) t(id, url, \"cog_3857_key\", \"proj:alt\", stats, st)) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", src))
  r <- repoint_parquet(src, dst, OLD, NEW)
  expect_identical(r$rows, 4); expect_identical(r$cols, c(url = 3L, `proj:alt` = 1L)); expect_identical(r$compression, "ZSTD")
  d <- dbGetQuery(con, sprintf("SELECT id, url, \"proj:alt\" alt, cog_3857_key k FROM read_parquet('%s') ORDER BY id, url", dst))
  expect_identical(d$url, c("https://new.example/marine-atlas/cog/a.tif", rep("https://new.example/marine-atlas/cog/b.tif", 2), "https://elsewhere.example/c.tif"))
  expect_identical(d$alt, c("https://new.example/x", NA, NA, "https://old.example/bucket-other/z"))
  expect_identical(d$k, sprintf("marine-atlas/cog_3857/%s.tif", c("a", "b", "b", "c")))
  expect_identical(dbGetQuery(con, sprintf("SELECT DISTINCT compression FROM parquet_metadata('%s')", dst))$compression, "ZSTD")
  expect_identical(dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", dst))[, 1:2],
                   dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", src))[, 1:2])
  # a table that names the host nowhere is a byte copy, and a snappy table stays snappy
  r0 <- repoint_parquet(dst, file.path(tmp, "out", "t2.parquet"), OLD, NEW)
  expect_identical(length(r0$cols), 0L); expect_identical(unname(tools::md5sum(dst)), unname(tools::md5sum(file.path(tmp, "out", "t2.parquet"))))
  sn <- file.path(tmp, "s.parquet"); dbExecute(con, sprintf("COPY (SELECT 'https://old.example/bucket/a' AS u) TO '%s' (FORMAT PARQUET, COMPRESSION SNAPPY)", sn))
  expect_identical(repoint_parquet(sn, file.path(tmp, "out", "s.parquet"), OLD, NEW)$compression, "SNAPPY")
  dbDisconnect(con, shutdown = TRUE)
})

test_that("repoint_duckdb_views(): https views and the model_cell glob are rebuilt and READ; other views and tables are untouched", {
  # two local folders stand in for the two hosts, so a rewritten view is validated against a file that exists
  old <- file.path(tmp, "host_old"); new <- file.path(tmp, "host_new"); s3 <- file.path(tmp, "s3_old")
  for (d in c(old, new)) dir.create(file.path(d, "v9", "tables"), recursive = TRUE)
  con <- dbConnect(duckdb())
  for (d in c(old, new)) {
    dbExecute(con, sprintf("COPY (SELECT 1 AS mdl_id, 'am|a' AS mdl_key UNION ALL SELECT 2, 'bl|b') TO '%s/v9/tables/model.parquet' (FORMAT PARQUET)", d))
    dbExecute(con, sprintf("COPY (SELECT 7 AS zone_id, 0.5 AS val) TO '%s/v9/tables/zone.parquet' (FORMAT PARQUET)", d))
  }
  mc <- function(root) for (id in 1:2) { p <- file.path(root, "v9", "serve", "model_cell", paste0("mdl_id=", id)); dir.create(p, recursive = TRUE)
    dbExecute(con, sprintf("COPY (SELECT %d AS cell_id, 0.25 AS val) TO '%s/data_0.parquet' (FORMAT PARQUET)", id * 10L, p)) }
  mc(s3); mc(new); dbDisconnect(con, shutdown = TRUE)
  src <- file.path(tmp, "serve.duckdb"); dst <- file.path(tmp, "out", "serve.duckdb")
  con <- dbConnect(duckdb(src))
  dbExecute(con, sprintf("CREATE VIEW model AS SELECT * FROM read_parquet('%s/v9/tables/model.parquet')", old))
  dbExecute(con, sprintf("CREATE VIEW \"zone\" AS SELECT *, val AS \"value\" FROM read_parquet('%s/v9/tables/zone.parquet')", old))
  dbExecute(con, sprintf("CREATE VIEW model_cell AS SELECT m.mdl_key, mc.mdl_id, mc.cell_id, mc.val FROM read_parquet('%s/v9/serve/model_cell/*/*.parquet', hive_partitioning = true) mc JOIN model m USING (mdl_id)", s3))
  dbExecute(con, "CREATE TABLE cell_grid AS SELECT 'usa05' AS grid_id, 7200 AS width")
  dbExecute(con, "CREATE VIEW local_only AS SELECT * FROM cell_grid")
  dbDisconnect(con, shutdown = TRUE)
  files  <- sprintf("%s/v9/serve/model_cell/mdl_id=%d/data_0.parquet", new, 1:2)
  mc_sql <- sprintf("CREATE OR REPLACE VIEW model_cell AS SELECT m.mdl_key, mc.mdl_id, mc.cell_id, mc.val, mc.val AS value FROM read_parquet([%s], hive_partitioning = true) mc JOIN model m USING (mdl_id)",
                    paste0("'", files, "'", collapse = ", "))
  md5_src <- unname(tools::md5sum(src))
  r <- repoint_duckdb_views(src, dst, old, new, from_s3 = s3, model_cell_sql = mc_sql)
  expect_identical(r, data.frame(view = c("local_only", "model", "model_cell", "zone"), action = c("kept", "https", "model_cell", "https")))
  expect_identical(unname(tools::md5sum(src)), md5_src)                        # the source file is never modified
  con <- dbConnect(duckdb(dst, read_only = TRUE))
  sql <- dbGetQuery(con, "SELECT view_name, sql FROM duckdb_views() WHERE NOT internal")
  expect_false(any(grepl(old, sql$sql, fixed = TRUE) | grepl(s3, sql$sql, fixed = TRUE)))
  expect_identical(dbGetQuery(con, "SELECT value FROM zone")$value, 0.5)       # the alias survived the rewrite
  expect_equal(dbGetQuery(con, "SELECT mdl_key, cell_id FROM model_cell ORDER BY mdl_id"), data.frame(mdl_key = c("am|a", "bl|b"), cell_id = c(10, 20)), ignore_attr = TRUE)
  expect_identical(dbGetQuery(con, "SELECT width FROM local_only")$width, 7200L)
  dbDisconnect(con, shutdown = TRUE)
  # an s3 view with no replacement given, and an s3 view that is not model_cell, are errors: never a silent skip
  expect_error(repoint_duckdb_views(src, file.path(tmp, "out", "x.duckdb"), old, new, from_s3 = s3), "model_cell")
  # a rewritten view whose new source does not exist FAILS at the rewrite (DuckDB validates on create)
  expect_error(repoint_duckdb_views(src, file.path(tmp, "out", "y.duckdb"), old, file.path(tmp, "nowhere"), from_s3 = s3, model_cell_sql = mc_sql))
})

# ---- libs/paths.R: the store is named once ---------------------------------------------------------------
test_that("libs/paths.R reads the store from the storage host; MSENS_STORE_BASE moves all of it; no AWS name is left", {
  e <- new.env(); with_env(c(MSENS_STORE_BASE = NA), sys.source(here::here("libs/paths.R"), envir = e))
  expect_identical(e$store_base, "https://storage.oceanmetrics.io")
  expect_identical(e$atlas_http, "https://storage.oceanmetrics.io/marine-atlas")
  expect_identical(e$obis_h3_url, "https://storage.oceanmetrics.io/obis-h3")
  expect_identical(om_prefix(e$s3_atlas), "marine-atlas")                      # the s3:// spelling is a key root, nothing more
  expect_identical(om_prefix(paste0(e$s3_atlas, "/v11/tables/")), "marine-atlas/v11/tables")
  vals <- unlist(Filter(function(x) is.character(x) && length(x) == 1, mget(ls(e), envir = e)))
  expect_identical(names(vals)[grepl("amazonaws|oceanmetrics\\.io-public", vals)], character())
  e2 <- new.env(); with_env(c(MSENS_STORE_BASE = "https://h.example/"), sys.source(here::here("libs/paths.R"), envir = e2))
  expect_identical(c(e2$atlas_http, e2$obis_h3_url), c("https://h.example/marine-atlas", "https://h.example/obis-h3"))
})

cat("test_r2_only.R: all assertions passed\n")
