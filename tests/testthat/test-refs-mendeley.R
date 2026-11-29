test_that(".mendeley_parse_legacy_citation reads classic CSL_CITATION field codes", {
  instr <- paste0(
    ' ADDIN CSL_CITATION {"citationItems":[{"id":1,"itemData":',
    '{"type":"article-journal","title":"Example title",',
    '"author":[{"family":"Doe","given":"Jane"}],',
    '"issued":{"date-parts":[[2019]]}}}]}'
  )

  csl <- .mendeley_parse_legacy_citation(instr)

  expect_false(is.null(csl))
  expect_length(csl$citationItems, 1)
})

test_that(".mendeley_parse_legacy_citation handles the older UUID-tagged form", {
  instr <- paste0(
    " ADDIN Mendeley Citation{abc-123} CSL_CITATION ",
    '{"citationItems":[{"id":1,"itemData":{"title":"X"}}]}'
  )

  csl <- .mendeley_parse_legacy_citation(instr)

  expect_false(is.null(csl))
})

test_that(".mendeley_parse_sdt_citation decodes a base64 content control tag", {
  json <- '{"citationItems":[{"id":1,"itemData":{"title":"Example title"}}]}'
  tag_val <- paste0("MENDELEY_CITATION_v3_", base64enc::base64encode(charToRaw(json)))

  sdt_xml <- paste0(
    '<w:sdt xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">',
    '<w:sdtPr><w:tag w:val="', tag_val, '"/></w:sdtPr>',
    "<w:sdtContent><w:r><w:t>(Doe, 2020)</w:t></w:r></w:sdtContent></w:sdt>"
  )
  sdt_node <- xml2::read_xml(sdt_xml)

  csl <- .mendeley_parse_sdt_citation(sdt_node)

  expect_false(is.null(csl))
  expect_equal(csl$citationItems[[1]]$itemData$title, "Example title")
})

test_that(".mendeley_parse_sdt_citation returns NULL for an unrelated sdt", {
  sdt_xml <- paste0(
    '<w:sdt xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">',
    '<w:sdtPr><w:tag w:val="SomeOtherControl"/></w:sdtPr>',
    "<w:sdtContent/></w:sdt>"
  )
  sdt_node <- xml2::read_xml(sdt_xml)

  expect_null(.mendeley_parse_sdt_citation(sdt_node))
})
