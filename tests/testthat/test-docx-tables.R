.wns <- 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'

test_that(".docx_table_to_grid expands w:gridSpan across columns", {
  tbl_xml <- xml2::read_xml(paste0(
    '<w:tbl ', .wns, '>',
    '<w:tr><w:tc><w:tcPr><w:gridSpan w:val="2"/></w:tcPr>',
    '<w:p><w:r><w:t>Wide</w:t></w:r></w:p></w:tc></w:tr>',
    "</w:tbl>"
  ))

  grid <- .docx_table_to_grid(tbl_xml)

  expect_equal(grid$rows[[1]], c("Wide", "Wide"))
})

test_that(".docx_table_to_grid fills a w:vMerge continuation cell from the row above", {
  tbl_xml <- xml2::read_xml(paste0(
    '<w:tbl ', .wns, '>',
    '<w:tr><w:tc><w:tcPr><w:vMerge w:val="restart"/></w:tcPr>',
    '<w:p><w:r><w:t>Spans two rows</w:t></w:r></w:p></w:tc>',
    '<w:tc><w:p><w:r><w:t>Row 1 col 2</w:t></w:r></w:p></w:tc></w:tr>',
    '<w:tr><w:tc><w:tcPr><w:vMerge/></w:tcPr><w:p/></w:tc>',
    '<w:tc><w:p><w:r><w:t>Row 2 col 2</w:t></w:r></w:p></w:tc></w:tr>',
    "</w:tbl>"
  ))

  grid <- .docx_table_to_grid(tbl_xml)

  expect_equal(grid$rows[[1]], c("Spans two rows", "Row 1 col 2"))
  expect_equal(grid$rows[[2]], c("Spans two rows", "Row 2 col 2"))
})

test_that(".docx_extract_tables matches a caption paragraph immediately above the table", {
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', .wns, '><w:body>',
    '<w:p><w:pPr><w:pStyle w:val="TableCaption"/></w:pPr>',
    '<w:r><w:t>Table 1. Descriptive statistics.</w:t></w:r></w:p>',
    '<w:tbl><w:tr><w:tc><w:p><w:r><w:t>Cell</w:t></w:r></w:p></w:tc></w:tr></w:tbl>',
    "</w:body></w:document>"
  ))

  tables <- .docx_extract_tables(document_xml, caption_style_id = "TableCaption")

  expect_length(tables, 1)
  expect_equal(tables[[1]]$caption, "Table 1. Descriptive statistics.")
  expect_equal(tables[[1]]$rows[[1]], "Cell")
})

test_that(".docx_extract_tables leaves caption NA when no caption style is resolved", {
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', .wns, '><w:body>',
    '<w:tbl><w:tr><w:tc><w:p><w:r><w:t>Cell</w:t></w:r></w:p></w:tc></w:tr></w:tbl>',
    "</w:body></w:document>"
  ))

  tables <- .docx_extract_tables(document_xml, caption_style_id = NA_character_)

  expect_length(tables, 1)
  expect_true(is.na(tables[[1]]$caption))
})
