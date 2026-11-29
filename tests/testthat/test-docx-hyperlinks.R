.wns <- 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
.rns <- 'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'

test_that(".docx_extract_hyperlinks resolves r:id through the relationships map", {
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', .wns, ' ', .rns, '><w:body>',
    '<w:p><w:hyperlink r:id="rId5">',
    '<w:r><w:t>click here</w:t></w:r></w:hyperlink></w:p>',
    "</w:body></w:document>"
  ))
  relationships <- list(rId5 = "https://example.com/paper")

  links <- .docx_extract_hyperlinks(document_xml, relationships)

  expect_length(links, 1)
  expect_equal(links[[1]]$href, "https://example.com/paper")
  expect_equal(links[[1]]$link_text, "click here")
})

test_that(".docx_extract_hyperlinks skips a hyperlink whose relationship is missing", {
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', .wns, ' ', .rns, '><w:body>',
    '<w:p><w:hyperlink r:id="rIdMissing">',
    '<w:r><w:t>dead link</w:t></w:r></w:hyperlink></w:p>',
    "</w:body></w:document>"
  ))

  links <- .docx_extract_hyperlinks(document_xml, list())

  expect_length(links, 0)
})

test_that(".docx_extract_hyperlinks ignores internal anchor-only hyperlinks", {
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', .wns, ' ', .rns, '><w:body>',
    '<w:p><w:hyperlink w:anchor="_Ref123">',
    '<w:r><w:t>see Figure 1</w:t></w:r></w:hyperlink></w:p>',
    "</w:body></w:document>"
  ))

  links <- .docx_extract_hyperlinks(document_xml, list())

  expect_length(links, 0)
})
