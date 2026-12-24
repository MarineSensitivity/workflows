# libs/range_category.R -- the ONE category of a part of an IUCN range, from its presence and origin codes, with its colour.
# Used by review_iucn_ranges.qmd (maps, area tables) and publish_iucn_ranges.qmd (the published tables), so a category and its
# colour mean the same everywhere. Asserted code by code in scripts/test_range_category.R.
#
#   presence 4, 5, 6   possibly extinct, extinct, presence uncertain   never in the mask
#   origin 3, 4        introduced, vagrant                             whatever the presence among 1 to 3
#   presence 3         possibly extant
#   the rest           native                                          with the parts coded reintroduced or of uncertain origin
RANGE_COL <- c(native = "#2a78d6", `possibly extant` = "#1baf7a", introduced = "#eb6834", vagrant = "#4a3aa7",
               `possibly extinct` = "#8a8f98", extinct = "#52565c", `presence uncertain` = "#c3c6cb")
RANGE_MASK_COL <- RANGE_COL[1:4]                               # the categories a mask can hold, in the order a shared cell is given to

#' SQL for the category of a row with the integer columns `presence` and `origin`
range_category_sql <- function(presence = "presence", origin = "origin")
  sprintf("CASE WHEN %1$s = 4 THEN 'possibly extinct' WHEN %1$s = 5 THEN 'extinct' WHEN %1$s = 6 THEN 'presence uncertain'
                WHEN %2$s = 3 THEN 'introduced' WHEN %2$s = 4 THEN 'vagrant' WHEN %1$s = 3 THEN 'possibly extant'
                WHEN %1$s IN (1, 2) AND %2$s IN (1, 2, 5) THEN 'native' END", presence, origin)
