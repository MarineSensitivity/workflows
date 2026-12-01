# put the image-bearing tables into a rendered manuscript docx ----
# usage (from workflows/):  Rscript scripts/manuscript_mst/postprocess_docx.R _output/manuscript_mst.docx
# Quarto's Word writer drops images inside flextables, so figures.R writes those tables as one-cell slots
# ("TBLSLOT-{key}-END"; Quarto numbers and captions them) and this replaces each slot with its real table
# through officer, which keeps icons and inline histograms. Fails if a slot is left behind.

args <- commandArgs(T)
stopifnot(length(args) == 1, file.exists(args[1]))
f_docx <- normalizePath(args[1])  # (data.R reuses the name f)
suppressMessages({
  source(here::here("scripts/manuscript_mst/data.R"))
  source(here::here("scripts/manuscript_mst/figures.R"))
  if (grepl("supplement", f_docx)) source(here::here("scripts/manuscript_mst/supplement.R"))
})

doc <- read_docx(f_docx)
body_text <- function(doc) paste(docx_summary(doc)$text, collapse = "\n")
n_done <- 0
for (k in names(TABLE_SLOTS)) {
  key <- glue("TBLSLOT-{k}-END")
  if (!grepl(key, body_text(doc), fixed = T)) next
  doc <- cursor_reach(doc, key, fixed = T)
  doc <- body_add_flextable(doc, TABLE_SLOTS[[k]](), pos = "after", align = "left")
  # officer's cursor cannot delete a table element: drop the slot's w:tbl from the body XML directly
  # (Quarto wraps a captioned table in an outer layout table: remove only the innermost table holding the key)
  slot <- xml2::xml_find_all(docx_body_xml(doc),
    glue("//w:tbl[.//w:t[contains(., '{key}')] and not(.//w:tbl[.//w:t[contains(., '{key}')]])]"))
  stopifnot(length(slot) == 1)
  xml2::xml_remove(slot)
  n_done <- n_done + 1
  message("replaced slot ", k)
}
# supplement labels: Quarto writes "Figure S 1" (fig-title + space + number); make them "Figure S1"
# (the space is a no-break space, U+00A0)
tn <- xml2::xml_find_all(docx_body_xml(doc), "//w:t[contains(., 'Figure S') or contains(., 'Table S')]")
for (n in tn) xml2::xml_text(n) <- gsub("(Figure|Table) S[\u00a0 ]([0-9]+)", "\\1 S\\2", xml2::xml_text(n))

left <- regmatches(body_text(doc), gregexpr("TBLSLOT-[A-Za-z0-9_]+-END", body_text(doc)))[[1]]
if (length(left)) stop("slots without a builder in TABLE_SLOTS: ", paste(unique(left), collapse = ", "))
print(doc, target = f_docx)
message("wrote ", f_docx, " (", n_done, " tables)")
