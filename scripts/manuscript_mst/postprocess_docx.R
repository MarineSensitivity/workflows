# put the image-bearing tables into a rendered manuscript docx, then make the XML schema-valid ----
# usage (from workflows/):  Rscript scripts/manuscript_mst/postprocess_docx.R _output/manuscript_mst.docx
# 1. Quarto's Word writer drops images inside flextables, so figures.R writes those tables as one-cell slots
#    ("TBLSLOT-{key}-END"; Quarto numbers and captions them) and this replaces each slot with its real table
#    through officer, which keeps icons and inline histograms. Fails if a slot is left behind.
# 2. Supplement labels: Quarto writes "Figure S 1"; make them "Figure S1".
# 3. Schema hygiene (Word demanded a repair of the 2026-12-01 render): officer's docx_summary() annotates the nodes
#    it reads with bookkeeping attributes (run_index, tc_index, ...) that print() then writes out, and pandoc /
#    flextable emit a few elements out of schema order (tblPr jc after tblLayout, cell borders, paragraph shading,
#    OMML mcPr/rPr). Strip the former, reorder the latter, in document.xml and styles.xml.

args <- commandArgs(T)
stopifnot(length(args) == 1, file.exists(args[1]))
f_docx <- normalizePath(args[1])  # (data.R reuses the name f)
suppressMessages({
  source(here::here("scripts/manuscript_mst/data.R"))
  source(here::here("scripts/manuscript_mst/figures.R"))
  if (grepl("supplement", f_docx)) source(here::here("scripts/manuscript_mst/supplement.R"))
})
library(xml2)

doc  <- read_docx(f_docx)
body <- function() docx_body_xml(doc)
body_text <- function() xml_text(body())  # (not docx_summary(): it annotates the XML it reads)
n_done <- 0
for (k in names(TABLE_SLOTS)) {
  key <- glue("TBLSLOT-{k}-END")
  if (!grepl(key, body_text(), fixed = T)) next
  doc <- cursor_reach(doc, key, fixed = T)
  doc <- body_add_flextable(doc, TABLE_SLOTS[[k]](), pos = "after", align = "left")
  # officer's cursor cannot delete a table element: drop the slot's w:tbl from the body XML directly
  # (Quarto wraps a captioned table in an outer layout table: remove only the innermost table holding the key)
  slot <- xml_find_all(body(), glue("//w:tbl[.//w:t[contains(., '{key}')] and not(.//w:tbl[.//w:t[contains(., '{key}')]])]"))
  stopifnot(length(slot) == 1)
  xml_remove(slot)
  n_done <- n_done + 1
  message("replaced slot ", k)
}
# Word's table rules (it declared the 2026-12-01 renders unreadable and its repair rewrote exactly these):
# (a) Quarto wraps every captioned table or figure in a one-cell layout table whose cell ends with the inner table
#     and a bookmarkEnd, never a paragraph; unwrap them all, so the caption paragraph, its cross-reference bookmark
#     and the table or figure sit at body level;
# (b) every table cell must end with a paragraph; append an empty one where it does not;
# (c) two body-level tables may not touch; put an empty paragraph between them.
wrappers <- xml_find_all(body(), paste0(
  "/w:document/w:body/w:tbl[count(w:tr) = 1 and count(w:tr/w:tc) = 1",
  " and w:tr/w:tc/w:p/w:pPr/w:pStyle[@w:val = 'ImageCaption' or @w:val = 'TableCaption' or @w:val = 'Caption']]"))
for (wr in wrappers) {
  for (kid in xml_find_all(wr, "w:tr/w:tc/*[not(self::w:tcPr)]")) xml_add_sibling(wr, kid, .where = "before", .copy = T)
  xml_remove(wr)
}
if (length(wrappers)) message("unwrapped ", length(wrappers), " caption wrapper tables")
n_fix <- 0
for (tc in xml_find_all(body(), "//w:tc")) {
  last <- xml_children(tc); last <- last[[length(last)]]
  if (xml_name(last) != "p") { xml_add_child(tc, "w:p"); n_fix <- n_fix + 1 }
}
for (tb in xml_find_all(body(), "/w:document/w:body/w:tbl")) {
  nxt <- xml_find_first(tb, "following-sibling::*[not(self::w:bookmarkEnd) and not(self::w:bookmarkStart)][1]")
  if (!inherits(nxt, "xml_missing") && xml_name(nxt) == "tbl") { xml_add_sibling(tb, "w:p", .where = "after"); n_fix <- n_fix + 1 }
}
if (n_fix) message("added ", n_fix, " paragraphs (cell endings, between tables)")

left <- regmatches(body_text(), gregexpr("TBLSLOT-[A-Za-z0-9_]+-END", body_text()))[[1]]
if (length(left)) stop("slots without a builder in TABLE_SLOTS: ", paste(unique(left), collapse = ", "))

# supplement labels (the space is a no-break space, U+00A0)
for (n in xml_find_all(body(), "//w:t[contains(., 'Figure S') or contains(., 'Table S')]"))
  xml_text(n) <- gsub("(Figure|Table) S[  ]([0-9]+)", "\\1 S\\2", xml_text(n))

# schema hygiene ----
NS_M <- c(m = "http://schemas.openxmlformats.org/officeDocument/2006/math")
STRIP_ATTRS <- c("run_index", "run_content_index", "tc_index", "table_index", "paragraph_index", "row_index", "cell_index")
reorder_children <- function(nodes, order) {
  for (nd in nodes) {
    ch <- xml_children(nd); if (length(ch) < 2) next
    nm <- sub("^.*:", "", xml_name(ch, ns = xml_ns(nd)))
    rk <- match(nm, order); rk[is.na(rk)] <- length(order) + 1
    if (is.unsorted(rk)) {
      keep <- lapply(order(rk, seq_along(rk)), \(i) ch[[i]])  # stable; unknown children last
      for (x in keep) xml_add_child(nd, x, .copy = F)            # re-appending moves each node to the end, in order
    }
  }
}
ORD <- list(
  tblPr   = c("tblStyle", "tblpPr", "tblOverlap", "bidiVisual", "tblStyleRowBandSize", "tblStyleColBandSize", "tblW", "jc",
              "tblCellSpacing", "tblInd", "tblBorders", "shd", "tblLayout", "tblCellMar", "tblLook", "tblCaption", "tblDescription"),
  borders = c("top", "start", "left", "bottom", "end", "right", "insideH", "insideV", "tl2br", "tr2bl"),
  pBdr    = c("top", "left", "bottom", "right", "between", "bar"),
  pPr     = c("pStyle", "keepNext", "keepLines", "pageBreakBefore", "framePr", "widowControl", "numPr", "suppressLineNumbers",
              "pBdr", "shd", "tabs", "suppressAutoHyphens", "kinsoku", "wordWrap", "overflowPunct", "topLinePunct", "autoSpaceDE",
              "autoSpaceDN", "bidi", "adjustRightInd", "snapToGrid", "spacing", "ind", "contextualSpacing", "mirrorIndents",
              "suppressOverlap", "jc", "textDirection", "textAlignment", "textboxTightWrap", "outlineLvl", "divId", "cnfStyle",
              "rPr", "sectPr", "pPrChange"),
  mcPr    = c("count", "mcJc"),
  mrPr    = c("lit", "nor", "scr", "sty", "brk", "aln"))
fix_xml <- function(x) {
  for (a in STRIP_ATTRS) for (nd in xml_find_all(x, glue("//*[@*[local-name() = '{a}']]"))) {
    at <- xml_attrs(nd); keep <- at[sub("^.*:", "", names(at)) != a]
    for (nm in names(at)) xml_attr(nd, nm) <- NULL
    for (nm in names(keep)) xml_attr(nd, nm) <- keep[[nm]]
  }
  reorder_children(xml_find_all(x, "//w:tblPr"), ORD$tblPr)
  reorder_children(xml_find_all(x, "//w:tblBorders | //w:tcBorders"), ORD$borders)
  reorder_children(xml_find_all(x, "//w:pBdr"), ORD$pBdr)
  # Quarto writes two pPr into a figure-caption paragraph (one centering, one with the caption style): keep the last,
  # as the paragraph's first child
  for (p in xml_find_all(x, "//w:p[count(w:pPr) > 1]")) {
    pp <- xml_find_all(p, "w:pPr"); for (i in seq_len(length(pp) - 1)) xml_remove(pp[[i]])
    xml_add_child(p, pp[[length(pp)]], .where = 0, .copy = F)
  }
  reorder_children(xml_find_all(x, "//w:pPr"), ORD$pPr)
  reorder_children(xml_find_all(x, "//m:mcPr", ns = NS_M), ORD$mcPr)
  reorder_children(xml_find_all(x, "//m:r/m:rPr", ns = NS_M), ORD$mrPr)
  invisible(x)
}
print(doc, target = f_docx)

# fix the written package part by part (document.xml after officer has written it; styles.xml is not in officer's object)
tmp <- tempfile(); dir.create(tmp); unzip(f_docx, exdir = tmp)
for (part in c("word/document.xml", "word/styles.xml")) {
  p <- file.path(tmp, part); x <- read_xml(p); fix_xml(x); write_xml(x, p)
}
unlink(f_docx)
withr::with_dir(tmp, utils::zip(f_docx, list.files(".", recursive = T, all.files = T), flags = "-qX9"))
unlink(tmp, recursive = T)
message("wrote ", f_docx, " (", n_done, " tables)")
