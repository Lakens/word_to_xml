test_that(".zotero_parse_citation extracts CSL-JSON from a field instruction", {
  instr <- paste0(
    ' ADDIN ZOTERO_ITEM CSL_CITATION {"citationID":"abc123",',
    '"citationItems":[{"id":1,"itemData":{"type":"article-journal",',
    '"title":"Example title","container-title":"Example Journal",',
    '"volume":"10","issue":"2","DOI":"10.1/example",',
    '"author":[{"family":"Doe","given":"Jane"}],',
    '"issued":{"date-parts":[[2020]]}}}]} RND12345678'
  )

  csl <- .zotero_parse_citation(instr)

  expect_false(is.null(csl))
  expect_equal(csl$citationID, "abc123")
  expect_length(csl$citationItems, 1)
})

test_that(".zotero_parse_citation returns NULL for non-Zotero instructions", {
  expect_null(.zotero_parse_citation(" ADDIN EN.CITE <EndNote></EndNote>"))
})

test_that(".zotero_csl_to_ref converts itemData to the common reference shape", {
  item_data <- list(
    type = "article-journal",
    title = "Example title",
    `container-title` = "Example Journal",
    volume = "10",
    issue = "2",
    DOI = "10.1/example",
    author = list(list(family = "Doe", given = "Jane")),
    issued = list(`date-parts` = list(list(2020)))
  )

  ref <- .zotero_csl_to_ref(item_data)

  expect_equal(ref$title, "Example title")
  expect_equal(ref$source, "Example Journal")
  expect_equal(ref$year, "2020")
  expect_equal(ref$doi, "10.1/example")
  expect_equal(ref$authors[[1]]$family, "Doe")
  expect_equal(ref$authors[[1]]$given, "Jane")
})

test_that(".zotero_is_bibl recognises a bibliography field", {
  expect_true(.zotero_is_bibl(" ADDIN ZOTERO_BIBL {} CSL_BIBLIOGRAPHY RNDabc"))
  expect_false(.zotero_is_bibl(" ADDIN ZOTERO_ITEM CSL_CITATION {}"))
})

test_that(".zotero_csl_to_ref splits a CSL page range into fpage/lpage", {
  ref <- .zotero_csl_to_ref(list(page = "413-420"))
  expect_equal(ref$fpage, "413")
  expect_equal(ref$lpage, "420")

  single <- .zotero_csl_to_ref(list(page = "413"))
  expect_equal(single$fpage, "413")
  expect_true(is.na(single$lpage))
})

test_that(".zotero_csl_to_ref reads the URL field", {
  ref <- .zotero_csl_to_ref(list(URL = "https://example.com/paper"))
  expect_equal(ref$url, "https://example.com/paper")
})
