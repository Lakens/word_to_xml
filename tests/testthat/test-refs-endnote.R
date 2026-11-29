test_that(".endnote_parse_citation reads inline entity-escaped XML", {
  instr <- paste0(
    ' ADDIN EN.CITE <EndNote><Cite><Author>Doe</Author><Year>2020</Year>',
    '<RecNum>1</RecNum><record><rec-number>1</rec-number>',
    '<ref-type name="Journal Article">17</ref-type>',
    "<contributors><authors><author>Doe, Jane</author></authors></contributors>",
    "<titles><title>Example title</title>",
    "<secondary-title>Example Journal</secondary-title></titles>",
    "<pages>413-420</pages><volume>10</volume><number>2</number>",
    "<dates><year>2020</year></dates></record></Cite></EndNote>"
  )

  doc <- .endnote_parse_citation(instr)

  expect_false(is.null(doc))
  records <- xml2::xml_find_all(doc, ".//Cite/record")
  expect_length(records, 1)
})

test_that(".endnote_parse_citation returns NULL for non-EndNote instructions", {
  expect_null(.endnote_parse_citation(" ADDIN ZOTERO_ITEM CSL_CITATION {}"))
})

test_that(".endnote_record_to_ref reads authors, pages, and source", {
  xml_text <- paste0(
    "<record><rec-number>1</rec-number>",
    '<ref-type name="Journal Article">17</ref-type>',
    "<contributors><authors><author>Doe, Jane</author>",
    "<author>Roe, John A.</author></authors></contributors>",
    "<titles><title>Example title</title>",
    "<secondary-title>Example Journal</secondary-title></titles>",
    "<pages>413-420</pages><volume>10</volume><number>2</number>",
    "<dates><year>2020</year></dates></record>"
  )
  record <- xml2::read_xml(xml_text)

  ref <- .endnote_record_to_ref(record)

  expect_equal(ref$title, "Example title")
  expect_equal(ref$source, "Example Journal")
  expect_equal(ref$year, "2020")
  expect_equal(ref$fpage, "413")
  expect_equal(ref$lpage, "420")
  expect_length(ref$authors, 2)
  expect_equal(ref$authors[[1]]$family, "Doe")
  expect_equal(ref$authors[[1]]$given, "Jane")
})

test_that(".pages_split handles a single page and an empty string", {
  expect_equal(.pages_split("413")$fpage, "413")
  expect_true(is.na(.pages_split("413")$lpage))
  expect_true(is.na(.pages_split(NA_character_)$fpage))
  expect_true(is.na(.pages_split("")$fpage))
})

test_that(".pages_split handles en dash and em dash ranges", {
  expect_equal(.pages_split("413\u2013420")$fpage, "413")
  expect_equal(.pages_split("413\u2013420")$lpage, "420")
  expect_equal(.pages_split("413\u2014420")$lpage, "420")
})
