# Builds inst/word/zh/reference.docx from pandoc's default reference.docx,
# set to the journal's manuscript format: A4, margins 2.54 cm (top, bottom)
# and 3.17 cm (left, right), 12 pt PMingLiU for Chinese and Times New Roman
# for English, single spacing, page numbers, the four heading levels, and
# the paragraph styles the filter uses (FloatLabel, FloatTitle, TitleEN,
# AbstractTitle, Keywords).
# Run from the package root:
#   quarto pandoc -o /tmp/default.docx --print-default-data-file reference.docx
#   python3 dev/bep-zh/make_reference_docx.py /tmp/default.docx
import re, sys, zipfile

src = sys.argv[1]
out = "inst/word/zh/reference.docx"
zin = zipfile.ZipFile(src)
files = {n: zin.read(n) for n in zin.namelist()}

FONTS = '<w:rFonts w:ascii="Times New Roman" w:hAnsi="Times New Roman" w:eastAsia="PMingLiU" w:cs="Times New Roman"/>'

def ppr(jc=None, before=None, after=None, first=None, hanging=None, keep=False, outline=None):
    s = "<w:pPr>"
    if keep: s += "<w:keepNext/>"
    sp = '<w:spacing w:line="240" w:lineRule="auto"'
    sp += f' w:beforeLines="{before}" w:before="{before * 240 // 100}"' if before is not None else ' w:before="0"'
    sp += f' w:afterLines="{after}" w:after="{after * 240 // 100}"' if after is not None else ' w:after="0"'
    s += sp + "/>"
    if first: s += f'<w:ind w:firstLineChars="{first}" w:firstLine="480"/>'
    if hanging: s += f'<w:ind w:left="480" w:hanging="480"/>'
    if jc: s += f'<w:jc w:val="{jc}"/>'
    if outline is not None: s += f'<w:outlineLvl w:val="{outline}"/>'
    return s + "</w:pPr>"

def rpr(size=24, bold=False, italic=False):
    s = "<w:rPr>" + FONTS
    if bold: s += "<w:b/><w:bCs/>"
    if italic: s += "<w:i/><w:iCs/>"
    s += f'<w:color w:val="000000"/><w:sz w:val="{size}"/><w:szCs w:val="{size}"/></w:rPr>'
    return s

def style(sid, name, p, r, based="Normal", nxt="BodyText", kind="paragraph"):
    return (f'<w:style w:type="{kind}" w:customStyle="1" w:styleId="{sid}">'
            f'<w:name w:val="{name}"/><w:basedOn w:val="{based}"/><w:next w:val="{nxt}"/>'
            f'<w:qFormat/>{p}{r}</w:style>')

STYLES = {
    "Normal": style("Normal", "Normal", ppr(), rpr(), based="", nxt="Normal"),
    "BodyText": style("BodyText", "Body Text", ppr(first=200), rpr()),
    "FirstParagraph": style("FirstParagraph", "First Paragraph", ppr(first=200), rpr()),
    "Compact": style("Compact", "Compact", ppr(), rpr()),
    "Title": style("Title", "Title", ppr(jc="center", after=50), rpr(40, bold=True)),
    "TitleEN": style("TitleEN", "TitleEN", ppr(jc="center", after=50), rpr(36, bold=True)),
    "AbstractTitle": style("AbstractTitle", "AbstractTitle", ppr(jc="center", before=100, after=100, keep=True), rpr(bold=True)),
    "Abstract": style("Abstract", "Abstract", ppr(first=200), rpr()),
    "Keywords": style("Keywords", "Keywords", ppr(before=50), rpr()),
    "Heading1": style("Heading1", "heading 1", ppr(jc="center", before=100, after=100, keep=True, outline=0), rpr(bold=True)),
    "Heading2": style("Heading2", "heading 2", ppr(jc="left", before=100, after=100, keep=True, outline=1), rpr(bold=True)),
    "Heading3": style("Heading3", "heading 3", ppr(jc="left", before=100, after=50, keep=True, outline=2), rpr(bold=True)),
    "Heading4": style("Heading4", "heading 4", ppr(jc="left", before=50, keep=True, outline=3), rpr(bold=True)),
    "Heading4RunIn": style("Heading4RunIn", "Heading4RunIn", ppr(jc="left", before=50), rpr()),
    "FloatLabel": style("FloatLabel", "FloatLabel", ppr(jc="left", keep=True), rpr(bold=True)),
    "FloatLabelText": style("FloatLabelText", "FloatLabelText", ppr(jc="left", before=100, keep=True), rpr(bold=True)),
    "FloatTitle": style("FloatTitle", "FloatTitle", ppr(jc="left", after=50, keep=True), rpr()),
    "FloatNote": style("FloatNote", "FloatNote", ppr(jc="left", before=50), rpr()),
    "Bibliography": style("Bibliography", "Bibliography", ppr(hanging=True), rpr()),
    "ImageCaption": style("ImageCaption", "Image Caption", ppr(jc="left"), rpr()),
    "TableCaption": style("TableCaption", "Table Caption", ppr(jc="left", keep=True), rpr()),
    "Caption": style("Caption", "Caption", ppr(jc="left"), rpr()),
}

st = files["word/styles.xml"].decode("utf-8")
# document defaults: fonts, size, single spacing, Taiwan Chinese
st = re.sub(r"<w:docDefaults>.*?</w:docDefaults>",
            "<w:docDefaults><w:rPrDefault><w:rPr>" + FONTS +
            '<w:sz w:val="24"/><w:szCs w:val="24"/><w:lang w:val="en-US" w:eastAsia="zh-TW"/>'
            "</w:rPr></w:rPrDefault><w:pPrDefault><w:pPr>"
            '<w:spacing w:after="0" w:line="240" w:lineRule="auto"/></w:pPr></w:pPrDefault></w:docDefaults>',
            st, flags=re.S)
for sid, xml in STYLES.items():
    pat = re.compile(r'<w:style [^>]*w:styleId="%s".*?</w:style>' % sid, re.S)
    if pat.search(st):
        st = pat.sub(lambda m: xml, st, count=1)
    else:
        st = st.replace("</w:styles>", xml + "</w:styles>")
st = st.replace('<w:basedOn w:val=""/>', "")
# tables: three horizontal lines, no vertical lines
LINE = '<w:{0} w:val="single" w:sz="{1}" w:space="0" w:color="000000"/>'
table = ('<w:style w:type="table" w:default="1" w:styleId="Table">'
         '<w:name w:val="Table"/><w:basedOn w:val="TableNormal"/><w:uiPriority w:val="59"/><w:qFormat/>'
         '<w:tblPr><w:tblInd w:w="0" w:type="dxa"/><w:tblBorders>'
         + LINE.format("top", 8) + LINE.format("bottom", 8) +
         '<w:left w:val="nil"/><w:right w:val="nil"/><w:insideH w:val="nil"/><w:insideV w:val="nil"/>'
         '</w:tblBorders><w:tblCellMar><w:top w:w="29" w:type="dxa"/><w:left w:w="108" w:type="dxa"/>'
         '<w:bottom w:w="29" w:type="dxa"/><w:right w:w="108" w:type="dxa"/></w:tblCellMar></w:tblPr>'
         '<w:tblStylePr w:type="firstRow"><w:tcPr><w:tcBorders>' + LINE.format("bottom", 4) +
         '</w:tcBorders><w:vAlign w:val="bottom"/></w:tcPr></w:tblStylePr></w:style>')
tpat = re.compile(r'<w:style [^>]*w:styleId="Table".*?</w:style>', re.S)
st = tpat.sub(lambda m: table, st, count=1) if tpat.search(st) else st.replace("</w:styles>", table + "</w:styles>")
files["word/styles.xml"] = st.encode("utf-8")

# page: A4, margins, a header with the page number at the right
header = ('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>'
          '<w:hdr xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main" '
          'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">'
          '<w:p><w:pPr><w:jc w:val="right"/></w:pPr>'
          '<w:r><w:fldChar w:fldCharType="begin"/></w:r>'
          '<w:r><w:instrText xml:space="preserve"> PAGE </w:instrText></w:r>'
          '<w:r><w:fldChar w:fldCharType="separate"/></w:r><w:r><w:t>1</w:t></w:r>'
          '<w:r><w:fldChar w:fldCharType="end"/></w:r></w:p></w:hdr>')
files["word/header1.xml"] = header.encode("utf-8")
rels = files["word/_rels/document.xml.rels"].decode("utf-8")
rels = rels.replace("</Relationships>",
    '<Relationship Id="rIdThHeader1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/header" Target="header1.xml"/></Relationships>')
files["word/_rels/document.xml.rels"] = rels.encode("utf-8")
ct = files["[Content_Types].xml"].decode("utf-8")
if "header1.xml" not in ct:
    ct = ct.replace("</Types>",
        '<Override PartName="/word/header1.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.header+xml"/></Types>')
files["[Content_Types].xml"] = ct.encode("utf-8")

doc = files["word/document.xml"].decode("utf-8")
sect = ('<w:sectPr><w:headerReference w:type="default" r:id="rIdThHeader1"/>'
        '<w:pgSz w:w="11906" w:h="16838"/>'
        '<w:pgMar w:top="1440" w:right="1797" w:bottom="1440" w:left="1797" '
        'w:header="851" w:footer="567" w:gutter="0"/></w:sectPr>')
doc = re.sub(r"<w:sectPr.*?</w:sectPr>|<w:sectPr[^>]*/>", sect, doc, flags=re.S)
if "<w:sectPr>" not in doc:
    doc = doc.replace("</w:body>", sect + "</w:body>")
if 'xmlns:r=' not in doc[:2000]:
    doc = doc.replace("<w:document ", '<w:document xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" ', 1)
files["word/document.xml"] = doc.encode("utf-8")

order = ["[Content_Types].xml"] + [n for n in files if n != "[Content_Types].xml"]
with zipfile.ZipFile(out, "w", zipfile.ZIP_DEFLATED) as z:
    for n in order:
        z.writestr(n, files[n])
print("wrote", out)
