# wordtoxml

An R package that converts Word (`.docx`) manuscripts to [JATS](https://jats.nlm.nih.gov/) XML. The package is named `wordtoxml` (CRAN package names cannot contain underscores); the GitHub repository is named `word_to_xml`.

## Scope

- **Headers and sections** — recognised from paragraph heading styles (resolved through `word/styles.xml`, so this works regardless of the document's template or language).
- **Tables** — read from `w:tbl`, with merged cells (`gridSpan`/`vMerge`) expanded into a regular grid, and a caption read from the paragraph immediately above.
- **Figures** — embedded images are located and resolved to their media file inside the `.docx` archive, with a caption read from the paragraph immediately below.
- **Footnotes and endnotes** — read from `word/footnotes.xml`/`endnotes.xml` into a JATS `<fn-group>`.
- **Hyperlinks** — `w:hyperlink` runs are resolved through `word/_rels/document.xml.rels` to their target URL (the link text alone never carries it).
- **Equations** — `m:oMath`/`m:oMathPara` converted to MathML (`<disp-formula>`/`<inline-formula>`), covering text runs, fractions, sub/superscripts, radicals, and n-ary operators (sum/integral/product).
- **Tracked changes** — by default, the document is converted as though every tracked change were accepted (insertions kept, deletions dropped); `on_tracked_changes = "error"` instead rejects a document with any unresolved change.
- **Document metadata** — `docProps/core.xml` is read only as a fallback title and as provenance (recorded as a `<custom-meta-group>`), never as the author list: no part of a `.docx` reliably identifies a paper's actual authors, so author/affiliation extraction is not attempted.
- **References** — read from whichever citation manager wrote the document, in order of preference:
  - **Zotero**: `ADDIN ZOTERO_ITEM CSL_CITATION` field codes (CSL-JSON).
  - **Mendeley**: legacy `ADDIN CSL_CITATION` field codes (Mendeley Desktop), and the current Mendeley Cite add-in's `w:sdt` content controls tagged `MENDELEY_CITATION_v3_...` (base64-encoded JSON).
  - **EndNote**: `ADDIN EN.CITE` fields, holding `<EndNote><Cite>` XML either inline (entity-escaped) or base64-encoded in a `w:fldData` blob (`ADDIN EN.CITE.DATA`).
  - **Word's native bibliography**: `CITATION`/`BIBLIOGRAPHY` fields backed by `<b:Source>` records in `customXml/item*.xml` (References > Manage Sources).
  - **Fallback**: when no citation-manager data is found, the rendered bibliography text is parsed heuristically, with a DOI recognised if present. These entries are marked as low-confidence in the output.

## Usage

```r
word_to_jats("manuscript.docx", output_path = "manuscript.xml")
```

## Relationship to metacheck

This package produces JATS XML as its output format. [metacheck](https://github.com/scienceverse/metacheck)'s `xml_in_modules` branch already reads JATS (converting it internally to Grobid's TEI format) as part of its publisher-XML import pipeline, so `word_to_jats()` output is intended to be readable by `metacheck::read()` without further conversion.

## Testing against real documents

`tests/testthat/fixtures/` holds real `.docx` files produced by Zotero and Mendeley (sourced from [pandoc's own test suite](https://github.com/jgm/pandoc/tree/main/test/docx), GPL-2-or-later, used here only as test data), not just hand-built test XML. Testing against these surfaced real bugs that synthetic fixtures missed — see NEWS.md.

## Quarto documents

This package is not the right tool for documents authored in Quarto (`.qmd`) and rendered to `.docx`: Pandoc's citeproc (which Quarto uses) resolves citations itself and writes plain static bibliography text into the rendered `.docx`, with no Zotero/EndNote/Mendeley/native field codes for `wordtoxml`'s parsers to find. Quarto has its own mature, first-party JATS output (`format: jats`/`jats_archiving`/`jats_articleauthoring`, including automatic MECA bundling for journal submission via [Quarto Manuscripts](https://quarto.org/docs/manuscripts/)); for a Quarto-authored document, render directly to JATS with `quarto render manuscript.qmd --to jats` instead of routing it through Word.

## Real-world JATS corpus

`jats_corpus/` holds real, freely-downloadable JATS XML from PLOS, eLife, and PMC (PubMed Central), collected to stress-test [metacheck](https://github.com/scienceverse/metacheck)'s JATS reader against genuine producer diversity, since JATS is a tag-set standard with no single enforced vocabulary (see the folder's own README). Testing against it surfaced three real bugs in metacheck's `xml_in_modules` branch: [#739](https://github.com/scienceverse/metacheck/issues/739), [#740](https://github.com/scienceverse/metacheck/issues/740), [#741](https://github.com/scienceverse/metacheck/issues/741).
