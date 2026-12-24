#!/usr/bin/env Rscript
# test_range_category.R: every presence x origin code of the Red List has exactly the category written here
source(here::here("libs/range_category.R"))
want <- expand.grid(presence = 1:6, origin = 1:5)
want$cat <- c("native","native","possibly extant","possibly extinct","extinct","presence uncertain",              # native
              "native","native","possibly extant","possibly extinct","extinct","presence uncertain",              # reintroduced
              "introduced","introduced","introduced","possibly extinct","extinct","presence uncertain",          # introduced
              "vagrant","vagrant","vagrant","possibly extinct","extinct","presence uncertain",                   # vagrant
              "native","native","possibly extant","possibly extinct","extinct","presence uncertain")              # origin uncertain
con <- DBI::dbConnect(duckdb::duckdb()); duckdb::duckdb_register(con, "w", want)
got <- DBI::dbGetQuery(con, paste("SELECT cat, ", range_category_sql(), "got FROM w"))
bad <- DBI::dbGetQuery(con, paste("SELECT", range_category_sql("7", "1"), "a,", range_category_sql("1", "9"), "b"))
DBI::dbDisconnect(con, shutdown = TRUE)
stopifnot("a code has another category" = identical(got$cat, got$got), "an unknown code must have none" = all(is.na(bad)),
          "a category without a colour" = setequal(names(RANGE_COL), want$cat), "a colour twice" = !anyDuplicated(RANGE_COL),
          "the mask holds four" = identical(names(RANGE_MASK_COL), c("native", "possibly extant", "introduced", "vagrant")))
cat("test_range_category: 30 codes, 7 categories, ok\n")
