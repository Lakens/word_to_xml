# Real-world JATS corpus

Real, freely-downloadable JATS XML articles collected to stress-test [metacheck](https://github.com/scienceverse/metacheck)'s JATS reader (`xml_in_modules` branch) against genuine producer diversity, after three real bugs (scienceverse/metacheck#739, #740, #741) were found in it this way — none of which were caught by the reader's existing hand-built synthetic test fixtures.

JATS is not one fixed schema: it is three official NISO/NLM tag sets (Archiving and Interchange, Publishing, Article Authoring) under ANSI/NISO Z39.96-2021, plus the separate BITS standard for books. No single controlled vocabulary is enforced across producers, so the same semantic field (e.g. `publication-type`) legitimately has different real spellings depending on who or what wrote the file.

## Contents

### `plos/` — PLOS (Publishing DTD v1.1d3)

- `plos_sample1.xml` — PLOS ONE, DOI 10.1371/journal.pone.0308996
- `plos_sample2.xml` — PLOS Biology, DOI 10.1371/journal.pbio.3002814

Fetched via PLOS's own article API: `https://journals.plos.org/<journal>/article/file?id=<doi>&type=manuscript`. Uses `publication-type="journal"` (recognised correctly by metacheck's current `is_journal` check).

### `elife/` — eLife (Archiving and Interchange DTD v1.1d3)

- `elife_sample1.xml` — "Homo naledi, a new species of the genus Homo..." (elife-09560-v1)
- `elife_sample2.xml` — "Piezo1/2 mediate mechanotransduction..." (elife-52779-v2)

Fetched from `elifesciences/elife-article-xml` on GitHub. Also uses `publication-type="journal"`.

### `pmc/` — PubMed Central (various original publishers, re-tagged by NLM)

- `pmc_sample1.xml`, `pmc_sample2.xml`, `pmc_sample3.xml`, `pmc_sample4.xml` — fetched via NCBI's `efetch` API (`https://eutils.ncbi.nlm.nih.gov/entrez/eutils/efetch.fcgi?db=pmc&id=<PMCID>&retmode=xml`). Original publishers represented across their reference lists/metadata include Wiley, Springer, MDPI, Frontiers Media, and others — real publisher diversity aggregated through PMC's own re-tagging.
- `pmc_sample1_unwrapped.xml` — `pmc_sample1.xml` with the outer `<pmc-articleset>` element manually stripped to the bare `<article>`, demonstrating the fix for issue #741 (metacheck's `.xml_format()` does not recognise `<pmc-articleset>`, the wrapper `efetch` *always* adds, so none of `pmc_sample1-4.xml` are read as JATS at all in the current reader — 0 authors, every reference typed `"other"`). Confirmed fixed by using this unwrapped form instead.
- `pmc_sample_frontmatter_only.xml` — a real article PMC does not have full-text permission to redistribute (`<!--The publisher of this article does not allow downloading of the full text in XML form.-->`). Front matter (title, journal metadata) is present; body text is not. A genuine, legitimate real-world variant: metadata-only JATS.

## Licensing note

These files were sourced from pandoc's test suite and the publishers'/aggregators' own public APIs for research/testing purposes. PLOS and eLife are both fully open access (CC BY). PMC's own redistribution terms vary by the original publisher per article — `pmc_sample_frontmatter_only.xml` is a direct example of PMC itself withholding full-text redistribution for one article. Treat this corpus as test data, not as content to redistribute further.

## What each bug looked like against real files

| Issue | Symptom on real files | Root cause |
|---|---|---|
| [#739](https://github.com/scienceverse/metacheck/issues/739) | `paper$author$corresponding` is `FALSE` for every author in all 9 files, even where the source JATS declares `corresp="yes"` | `.tei_authors()` (`R/import-grobid.R`) hardcodes `corresponding = FALSE`, never reads it from any source |
| [#740](https://github.com/scienceverse/metacheck/issues/740) | A journal-article reference with `publication-type="article-journal"` (the CSL-JSON/Pandoc/Quarto/Zotero-style spelling) is classified `bib_type = "book_chapter"` | `is_journal` in `.jats_bibl()` (`R/import-jats.R`) only recognises `"journal"`/`"article"`/`"periodical"`, not `"article-journal"` |
| [#741](https://github.com/scienceverse/metacheck/issues/741) | All 4 `pmc_sample*.xml` files (fetched via NCBI's own `efetch` API) read as `format = "unknown"`: 0 authors, every reference typed `"other"` | `.xml_format()` only recognises JATS when the file's root element is `article` itself; `efetch` always wraps it in `<pmc-articleset>` |
