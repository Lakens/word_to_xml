# These fixtures are real .docx files produced by Zotero and Mendeley
# (not hand-built test XML), sourced from pandoc's own test suite
# (https://github.com/jgm/pandoc/tree/main/test/docx, GPL-2-or-later),
# used here only as test data to validate the citation parsers against
# genuine software output rather than assumptions about its format.

.fixture <- function(name) {
  testthat::test_path("fixtures", name)
}

test_that("word_to_jats extracts structured references from a real Zotero-authored docx", {
  skip_if_not(file.exists(.fixture("zotero_citations.docx")), "fixture not present")

  xml_string <- word_to_jats(.fixture("zotero_citations.docx"))
  article <- xml2::read_xml(xml_string)

  refs <- xml2::xml_find_all(article, ".//back/ref-list/ref")
  expect_length(refs, 3)

  dois <- xml2::xml_text(xml2::xml_find_all(article, ".//pub-id[@pub-id-type='doi']"))
  expect_true("10.1007/s00382-013-1683-2" %in% dois)

  # The rendered bibliography must not also appear as flattened body
  # prose: it is already represented as structured <ref-list> entries.
  body_text <- xml2::xml_text(xml2::xml_find_first(article, ".//body"))
  expect_false(grepl("Geophys. Res. Lett", body_text, fixed = TRUE))
})

test_that("word_to_jats extracts structured references from a real Mendeley-authored docx", {
  skip_if_not(file.exists(.fixture("mendeley_citations.docx")), "fixture not present")

  xml_string <- word_to_jats(.fixture("mendeley_citations.docx"))
  article <- xml2::read_xml(xml_string)

  refs <- xml2::xml_find_all(article, ".//back/ref-list/ref")
  expect_length(refs, 4)

  dois <- xml2::xml_text(xml2::xml_find_all(article, ".//pub-id[@pub-id-type='doi']"))
  expect_true("10.1145/1929887.1929902" %in% dois)

  body_text <- xml2::xml_text(xml2::xml_find_first(article, ".//body"))
  expect_false(grepl("ACM Inroads", body_text, fixed = TRUE))
})
