# Word formats

Files that `assemble_word()` passes to Quarto. The format follows
`paper/main.qmd` (`word_format()`).

## en: apaquarto

`float-pages.lua` puts a page break before each figure and table, so each
starts its own page after the references (apaquarto already breaks after
each one; no break is doubled). With `floatsintext: true` it instead
moves each figure and table right after the paragraph that first refers
to it, with no page break.

## zh: 教育心理學報中文稿

Used when `main.qmd` sets `lang: zh-TW` (or any `zh`). Made from the
journal's submission rules and style guide (2024 revision):

- `reference.docx`: A4; margins 2.54 cm top and bottom, 3.17 cm left and
  right; 12 pt PMingLiU (新細明體) for Chinese and Times New Roman for
  English; single spacing; page numbers at the top right; title 20 pt
  bold, centred; tables with a line above and below the header row and
  one at the bottom, no vertical lines (the journal does not say; this is
  the APA table);
  headings bold, level 1 centred, levels 2 to 4 left.
- `bep-zh.lua` (runs after Quarto):
  - first page: title, 摘要, 關鍵詞; last page: `title-en`,
    Abstract, Keywords (`abstract-en`, `keywords-en`);
  - headings numbered by level: none, （一）, 1., （1） (level 4 runs
    into its paragraph and ends in 。);
  - figures and tables after the text and before the references, one per
    page, with the number (bold) and the title on two lines above; with
    `floatsintext: true`, in the text instead, each right after the
    paragraph that first refers to it (the 稿約 asks for 圖表配合正文出現);
  - citations: （林小雨、陳大川，2021）, 林小雨與陳大川（2021）,
    （林小雨等人，2021）, （Marsh-Ito & Delgado, 2020）, Marsh-Ito 與
    Delgado（2020）, Chinese items first inside one bracket; `p. 5` on a
    Chinese item becomes 頁5.
- `bep-zh.csl`: references with Chinese titles or names come first, by
  stroke count, as 作者（年）：〈篇名〉。《期刊名》，卷，頁。 followed by the
  English version in [ ] and the DOI. The English version is the entry's
  `note` field in the .bib file. Other references follow APA 7.

`bep-zh.csl` is derived from the APA 7th edition CSL style (Creative
Commons Attribution-ShareAlike 3.0; see the `<info>` block in the file)
and is shared under the same licence.

Rebuild after a change (from the package root):

```
python3 dev/bep-zh/make_csl.py
quarto pandoc -o /tmp/default.docx --print-default-data-file reference.docx
python3 dev/bep-zh/make_reference_docx.py /tmp/default.docx
```
