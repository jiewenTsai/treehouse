# Builds inst/word/zh/bep-zh.csl from apa.csl (APA 7th, CC BY-SA 3.0).
# English items keep the APA rules. Items the filter marks with a language
# (titles or names in Chinese) follow the Chinese rules of the journal's
# style guide: full names joined by 、, （年）：〈篇名〉。《刊名》，卷，頁。
# then the English version in [ ] and the DOI. Chinese items sort first,
# by stroke count (the filter sets lang zh-TW-u-co-stroke), then English.
# Run from the package root: python3 dev/bep-zh/make_csl.py
import re

src = open("dev/bep-zh/apa.csl", encoding="utf-8").read()

# --- info ---------------------------------------------------------------
src = src.replace(
    "<title>American Psychological Association 7th edition</title>",
    "<title>Bulletin of Educational Psychology, Chinese manuscripts (treehouse)</title>")
src = src.replace("<title-short>APA</title-short>", "<title-short>BEP-zh</title-short>")
src = src.replace("<id>http://www.zotero.org/styles/apa</id>", "<id>treehouse-bep-zh</id>")
src = src.replace('<link href="http://www.zotero.org/styles/apa" rel="self"/>',
                  '<link href="http://www.zotero.org/styles/apa" rel="template"/>')
src = src.replace("<category field=\"generic-base\"/>",
                  "<category field=\"generic-base\"/>\n    <summary>Derived from the APA 7th edition style. "
                  "English items follow APA; Chinese items follow the journal's Chinese reference rules.</summary>")

# --- terms for the Chinese branch ----------------------------------------
locale_zh = """  <locale>
    <terms>
      <term name="et-al">et al.</term>
      <term name="and others">等人</term>
      <term name="no date" form="short">n.d.</term>
    </terms>
  </locale>
"""
src = src.replace('  <locale xml:lang="en">', locale_zh + '  <locale xml:lang="en">', 1)

# --- macros ---------------------------------------------------------------
macros = """  <macro name="zh-group">
    <choose>
      <if variable="language">
        <text value="0"/>
      </if>
      <else>
        <text value="1"/>
      </else>
    </choose>
  </macro>
  <macro name="zh-names-intext">
    <names variable="author">
      <name form="long" delimiter="、"/>
      <et-al term="and others"/>
      <substitute>
        <names variable="editor"/>
        <text variable="title" form="short"/>
      </substitute>
    </names>
  </macro>
  <macro name="zh-locator">
    <choose>
      <if locator="page">
        <text variable="locator" prefix="頁"/>
      </if>
      <else-if variable="locator">
        <group>
          <label variable="locator" form="short"/>
          <text variable="locator"/>
        </group>
      </else-if>
    </choose>
  </macro>
  <macro name="en-locator">
    <choose>
      <if locator="page">
        <text variable="locator" prefix="p. "/>
      </if>
      <else>
        <text macro="citation-locator"/>
      </else>
    </choose>
  </macro>
  <macro name="zh-names-bib">
    <choose>
      <if variable="author">
        <names variable="author">
          <name form="long" delimiter="、"/>
        </names>
      </if>
      <else-if variable="editor">
        <group>
          <names variable="editor">
            <name form="long" delimiter="、"/>
          </names>
          <text value="（主編）"/>
        </group>
      </else-if>
    </choose>
  </macro>
  <macro name="zh-date">
    <group prefix="（" suffix="）">
      <choose>
        <if variable="issued">
          <date variable="issued">
            <date-part name="year"/>
          </date>
          <text variable="year-suffix"/>
        </if>
        <else-if variable="status">
          <text variable="status"/>
        </else-if>
        <else>
          <text term="no date" form="short"/>
        </else>
      </choose>
    </group>
  </macro>
  <macro name="zh-body">
    <choose>
      <if type="article-journal article-magazine article-newspaper review" match="any">
        <text variable="title" prefix="〈" suffix="〉。"/>
        <group delimiter="，" suffix="。">
          <text variable="container-title" prefix="《" suffix="》"/>
          <text variable="volume"/>
          <text variable="page"/>
          <text variable="number"/>
        </group>
      </if>
      <else-if type="chapter entry entry-dictionary entry-encyclopedia" match="any">
        <text variable="title" prefix="〈" suffix="〉。"/>
        <group delimiter="，" suffix="。">
          <group>
            <text value="見"/>
            <names variable="editor">
              <name form="long" delimiter="、"/>
            </names>
            <text value="（主編）"/>
          </group>
          <text variable="container-title" prefix="《" suffix="》"/>
          <text variable="page" prefix="頁"/>
        </group>
        <text variable="publisher" suffix="。"/>
      </else-if>
      <else-if type="thesis">
        <text variable="title" prefix="《" suffix="》"/>
        <group delimiter="，" prefix="（" suffix="）">
          <text variable="genre"/>
          <text variable="publisher"/>
        </group>
        <text value="。"/>
      </else-if>
      <else-if type="paper-conference speech" match="any">
        <text variable="title" prefix="〈" suffix="〉"/>
        <text variable="genre" prefix="（" suffix="）"/>
        <text value="。"/>
        <group delimiter="，" suffix="。">
          <choose>
            <if variable="event-title">
              <text variable="event-title"/>
            </if>
            <else>
              <text variable="container-title"/>
            </else>
          </choose>
          <text variable="event-place"/>
        </group>
      </else-if>
      <else-if type="report">
        <text variable="title" prefix="《" suffix="》"/>
        <text variable="number" prefix="（計畫編號：" suffix="）"/>
        <text value="。"/>
        <group delimiter="，" suffix="。">
          <text variable="genre"/>
          <text variable="publisher"/>
        </group>
      </else-if>
      <else>
        <text variable="title" prefix="《" suffix="》"/>
        <text variable="edition" prefix="（" suffix="）"/>
        <text value="。"/>
        <text variable="publisher" suffix="。"/>
      </else>
    </choose>
  </macro>
  <macro name="zh-bib">
    <group>
      <text macro="zh-names-bib"/>
      <text macro="zh-date"/>
      <text value="："/>
      <text macro="zh-body"/>
      <text variable="note" prefix="[" suffix="]"/>
      <choose>
        <if variable="DOI">
          <text variable="DOI" prefix=" https://doi.org/"/>
        </if>
        <else-if variable="URL">
          <text variable="URL" prefix=" "/>
        </else-if>
      </choose>
    </group>
  </macro>
"""
src = src.replace('  <macro name="author-bib">', macros + '  <macro name="author-bib">', 1)

# --- citation --------------------------------------------------------------
old_cit = """    <layout prefix="(" suffix=")" delimiter="; ">
      <group delimiter=", ">
        <text macro="author-intext"/>
        <text macro="date-intext"/>
        <text macro="citation-locator"/>
      </group>
    </layout>"""
new_cit = """    <layout prefix="（" suffix="）" delimiter="；">
      <choose>
        <if variable="language">
          <group delimiter="，">
            <text macro="zh-names-intext"/>
            <text macro="date-intext"/>
            <text macro="zh-locator"/>
          </group>
        </if>
        <else>
          <group delimiter=", ">
            <text macro="author-intext"/>
            <text macro="date-intext"/>
            <text macro="en-locator"/>
          </group>
        </else>
      </choose>
    </layout>"""
assert old_cit in src
src = src.replace(old_cit, new_cit)

src = src.replace("""    <sort>
      <key macro="author-sort" names-min="3" names-use-first="1"/>""", """    <sort>
      <key macro="zh-group"/>
      <key macro="author-sort" names-min="3" names-use-first="1"/>""")

# --- bibliography ------------------------------------------------------------
src = src.replace("""    <sort>
      <key macro="author-sort"/>
      <key macro="date-sort-group" sort="ascending"/>""", """    <sort>
      <key macro="zh-group"/>
      <key macro="author-sort"/>
      <key macro="date-sort-group" sort="ascending"/>""")
src = src.replace('line-spacing="2"', 'line-spacing="1"')
old_bib = """        <if type="bill hearing legal_case legislation regulation treaty" match="any">
          <!-- Legal items have different orders and delimiters -->
          <text macro="legal-cites"/>
        </if>"""
assert old_bib in src
src = src.replace(old_bib, """        <if variable="language">
          <text macro="zh-bib"/>
        </if>
""" + old_bib.replace("<if type", "<else-if type").replace("</if>", "</else-if>"), 1)

open("inst/word/zh/bep-zh.csl", "w", encoding="utf-8").write(src)
print("wrote inst/word/zh/bep-zh.csl")
