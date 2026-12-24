#!/usr/bin/env Rscript
# check_om_store.R: show, as two DRY RUNS of the real publisher, what the "R2 only" switch does -- uploads nothing.
#
#   Rscript scripts/check_om_store.R        # on a machine that holds the publisher (the Mac mini); exit 1 on a miss
#
# The switch is the environment variable OM_STORE (libs/om_publish.R): unset, a publish writes R2 then S3; with
# OM_STORE=r2 every om_publish() call passes `--only-r2` and the S3 leg is skipped. This script publishes one
# three-byte probe file to a prefix no reader uses, twice, both times as the publisher's dry run (`really = FALSE`
# is fixed below; there is no flag that turns it on), and asserts from the publisher's own plan lines that
#   OM_STORE unset  plans an R2 leg and an S3 leg
#   OM_STORE=r2     plans an R2 leg and NO S3 leg, and the readiness check asks for no AWS credential
# The fixture half of the same rule (the arguments, with a fake runner) is scripts/test_r2_only.R.
suppressMessages(library(glue))
source(here::here("libs/om_publish.R"))

probe_dir <- file.path(tempdir(), "check_om_store"); dir.create(probe_dir, showWarnings = FALSE)
writeLines("{}", file.path(probe_dir, "r2only_dryrun_probe.json"))
prefix <- "marine-atlas/_r2only_probe"

legs <- function(out) c(r2 = any(grepl("^r2\\s", out)), s3 = any(grepl("^s3\\s", out)))
run_mode <- function(store_env) {
  old <- Sys.getenv("OM_STORE", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("OM_STORE") else Sys.setenv(OM_STORE = old))
  if (is.na(store_env)) Sys.unsetenv("OM_STORE") else Sys.setenv(OM_STORE = store_env)
  cat(sprintf("\n---- OM_STORE %s: om_store() = '%s' (%s) ----\n", if (is.na(store_env)) "unset" else paste0("= ", store_env), om_store(), om_store_label()))
  ready <- om_publish_ready()
  cat(sprintf("om_publish_ready(): %s%s\n", as.logical(ready), if (isTRUE(as.logical(ready))) "" else paste0(" (", attr(ready, "why"), ")")))
  out <- om_publish(probe_dir, prefix, really = FALSE)                       # DRY RUN, always
  stopifnot("the publisher ran as a dry run" = any(grepl("dry run", out, fixed = TRUE)) && !any(grepl("--really\\b.*uploaded|^upload:", out)))
  list(store = om_store(), legs = legs(out), ready = isTRUE(as.logical(ready)))
}

both <- run_mode(NA)
r2   <- run_mode("r2")
ok <- c(`unset: R2 leg planned`       = both$legs[["r2"]],
        `unset: S3 leg planned`       = both$legs[["s3"]],
        `OM_STORE=r2: R2 leg planned` = r2$legs[["r2"]],
        `OM_STORE=r2: S3 leg SKIPPED` = !r2$legs[["s3"]],
        `OM_STORE=r2: publisher ready without an AWS check` = r2$ready)
cat("\n"); for (n in names(ok)) cat(sprintf("  %-52s %s\n", n, if (ok[[n]]) "ok" else "MISS"))
if (!all(ok)) quit(status = 1)
cat("check_om_store: PASS (two dry runs; nothing uploaded)\n")
