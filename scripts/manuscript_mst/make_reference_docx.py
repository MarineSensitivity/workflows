"""Build libs/manuscript_reference.docx: pandoc's default reference document restyled for a
manuscript under review (Calibri 11 pt, 1.5 line spacing, 1-inch margins, continuous line
numbers for Track Changes comments, page numbers in the footer, compact tables and captions).

run from workflows/:  python3 scripts/manuscript_mst/make_reference_docx.py
"""
import re, shutil, subprocess, tempfile, zipfile
from pathlib import Path

OUT = Path("libs/manuscript_reference.docx")
tmp = Path(tempfile.mkdtemp())
src = tmp / "default.docx"
subprocess.run(["pandoc", "-o", str(src), "--print-default-data-file", "reference.docx"], check=True)
with zipfile.ZipFile(src) as z:
    z.extractall(tmp / "x")
x = tmp / "x"

# styles ----
st = (x / "word/styles.xml").read_text(encoding="utf-8")
def set_rpr_defaults(s):
    # document defaults: Calibri 11 pt
    s = re.sub(r'<w:rPrDefault>.*?</w:rPrDefault>',
               '<w:rPrDefault><w:rPr><w:rFonts w:ascii="Calibri" w:hAnsi="Calibri" w:eastAsia="Calibri" w:cs="Calibri"/>'
               '<w:sz w:val="22"/><w:szCs w:val="22"/><w:lang w:val="en-US"/></w:rPr></w:rPrDefault>', s, flags=re.S)
    return s
st = set_rpr_defaults(st)
def style_ppr(s, sid, ppr):
    # replace (or insert) the pPr of one style
    m = re.search(r'(<w:style [^>]*w:styleId="%s"[^>]*>)(.*?)(</w:style>)' % sid, s, flags=re.S)
    if not m: return s
    body = re.sub(r'<w:pPr>.*?</w:pPr>|<w:pPr/>', '', m.group(2), flags=re.S)
    body = re.sub(r'(<w:qFormat/>|<w:uiPriority[^>]*/>|<w:link [^>]*/>|<w:basedOn [^>]*/>|<w:next [^>]*/>|<w:name [^>]*/>)(?!.*(<w:qFormat/>|<w:uiPriority[^>]*/>|<w:link [^>]*/>|<w:basedOn [^>]*/>|<w:next [^>]*/>|<w:name [^>]*/>))',
                  r'\1' + ppr, body, count=1, flags=re.S)
    return s[:m.start()] + m.group(1) + body + m.group(3) + s[m.end():]
body_ppr = '<w:pPr><w:spacing w:before="0" w:after="120" w:line="360" w:lineRule="auto"/></w:pPr>'
for sid in ["BodyText", "FirstParagraph"]:
    st = style_ppr(st, sid, body_ppr)
for sid in ["Compact"]:
    st = style_ppr(st, sid, '<w:pPr><w:spacing w:before="0" w:after="0" w:line="240" w:lineRule="auto"/></w:pPr>')
for sid in ["Caption", "TableCaption", "ImageCaption"]:
    st = style_ppr(st, sid, '<w:pPr><w:keepNext/><w:spacing w:before="60" w:after="180" w:line="260" w:lineRule="auto"/></w:pPr>')
# captions: 10 pt, not italic
st = re.sub(r'(<w:style [^>]*w:styleId="(?:Caption|ImageCaption|TableCaption)"[^>]*>.*?)<w:rPr>.*?</w:rPr>',
            r'\1<w:rPr><w:sz w:val="20"/><w:szCs w:val="20"/></w:rPr>', st, flags=re.S)
# headings: dark blue-grey, sans, modest sizes
for sid, sz in [("Heading1", 30), ("Heading2", 26), ("Heading3", 23), ("Title", 36), ("Subtitle", 24)]:
    st = re.sub(r'(<w:style [^>]*w:styleId="%s"[^>]*>.*?)<w:rPr>.*?</w:rPr>' % sid,
                r'\1<w:rPr><w:rFonts w:ascii="Calibri" w:hAnsi="Calibri"/><w:b/><w:color w:val="1F3B57"/><w:sz w:val="%d"/><w:szCs w:val="%d"/></w:rPr>' % (sz, sz),
                st, count=1, flags=re.S)
(x / "word/styles.xml").write_text(st, encoding="utf-8")

# section: letter, 1-inch margins, continuous line numbers, footer page number ----
doc = (x / "word/document.xml").read_text(encoding="utf-8")
footer_rel = "rIdFtrPg"
sect = ('<w:sectPr><w:footerReference w:type="default" r:id="%s"/>'
        '<w:pgSz w:w="12240" w:h="15840"/>'
        '<w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440" w:header="720" w:footer="720" w:gutter="0"/>'
        '<w:lnNumType w:countBy="1" w:restart="continuous"/></w:sectPr>' % footer_rel)
doc = re.sub(r'<w:sectPr.*?</w:sectPr>', sect, doc, flags=re.S)
if 'xmlns:r=' not in doc[:2000]:
    doc = doc.replace('<w:document ', '<w:document xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" ', 1)
(x / "word/document.xml").write_text(doc, encoding="utf-8")
(x / "word/footer_pg.xml").write_text(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>'
    '<w:ftr xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">'
    '<w:p><w:pPr><w:jc w:val="center"/></w:pPr>'
    '<w:r><w:fldChar w:fldCharType="begin"/></w:r><w:r><w:instrText xml:space="preserve"> PAGE </w:instrText></w:r>'
    '<w:r><w:fldChar w:fldCharType="separate"/></w:r><w:r><w:t>1</w:t></w:r><w:r><w:fldChar w:fldCharType="end"/></w:r>'
    '</w:p></w:ftr>', encoding="utf-8")
rels = (x / "word/_rels/document.xml.rels").read_text(encoding="utf-8")
rels = rels.replace('</Relationships>',
    '<Relationship Id="%s" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/footer" Target="footer_pg.xml"/></Relationships>' % footer_rel)
(x / "word/_rels/document.xml.rels").write_text(rels, encoding="utf-8")
ct = (x / "[Content_Types].xml").read_text(encoding="utf-8")
if 'footer_pg.xml' not in ct:
    ct = ct.replace('</Types>', '<Override PartName="/word/footer_pg.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.footer+xml"/></Types>')
(x / "[Content_Types].xml").write_text(ct, encoding="utf-8")

OUT.parent.mkdir(exist_ok=True)
if OUT.exists(): OUT.unlink()
with zipfile.ZipFile(OUT, "w", zipfile.ZIP_DEFLATED) as z:
    for p in sorted(x.rglob("*")):
        if p.is_file(): z.write(p, p.relative_to(x).as_posix())
shutil.rmtree(tmp)
print("wrote", OUT)
