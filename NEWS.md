# wordtoxml 0.0.0.9000

- Initial scaffold: `word_to_jats()` converts a `.docx` file to JATS XML.
- Headers/sections recognised via `word/styles.xml` heading-style resolution.
- Tables read from `w:tbl`, including merged cells (`gridSpan` and `vMerge`, the latter previously undocumented-but-unimplemented), with captions matched from the paragraph immediately above.
- Figures located and resolved to their media file, with captions matched from the paragraph immediately below. Fixed a crash in relationship-ID extraction that the original figure code never exercised (no test previously covered it).
- Footnotes and endnotes read from `word/footnotes.xml`/`endnotes.xml` into a JATS `<fn-group>`.
- Hyperlinks resolved through `word/_rels/document.xml.rels` to their target URL, listed in back matter.
- Tracked changes: documents are converted as though all changes were accepted by default (fixed a bug where deleted text was silently included in extracted body/table/caption/footnote text); `on_tracked_changes = "error"` rejects a document with unresolved changes instead.
- Document metadata (`docProps/core.xml`) read as a fallback title and provenance only, never as the author list.
- References extracted from Zotero, Mendeley (legacy and Mendeley Cite), EndNote field codes, and Word's own native bibliography feature (`customXml` source records), with a plain-text fallback (now also recognising a DOI) for documents without recognised citation-manager data.
- Reference page ranges (`fpage`/`lpage`) are now populated for Zotero/Mendeley/Word-native references; previously only EndNote split its page range.
- Reference `url` field threaded through all four sources into a JATS `<ext-link>`.
- Equations (`m:oMath`/`m:oMathPara`) converted to MathML and embedded as `<disp-formula>`/`<inline-formula>`, covering text runs, fractions, sub/superscripts, radicals, and n-ary operators (sum/integral/product). This is an independent implementation of the public OOXML Math <-> MathML structural correspondence, not a translation of Microsoft's own `omml2mml.xsl`.
- Validated against real Zotero- and Mendeley-authored `.docx` files (sourced from pandoc's test suite; see `tests/testthat/fixtures/`), not just hand-built test XML. This surfaced and fixed a real bug: the rendered bibliography was duplicated as flattened body prose in addition to appearing as structured `<ref-list>` entries. A rendered bibliography is now recognised by the field that starts it (`ADDIN ZOTERO_BIBL`, `ADDIN Mendeley Bibliography`, `ADDIN EN.REFLIST`, or `BIBLIOGRAPHY`) and excluded from body text, since every reference after the first is its own plain paragraph with no field marker of its own.
