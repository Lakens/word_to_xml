.wns <- 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'

.tc_doc <- function() {
  xml2::read_xml(paste0(
    '<w:document ', .wns, '><w:body><w:p>',
    "<w:r><w:t>Hello </w:t></w:r>",
    '<w:ins w:id="1" w:author="A" w:date="2024-01-01T00:00:00Z">',
    "<w:r><w:t>new </w:t></w:r></w:ins>",
    '<w:del w:id="2" w:author="A" w:date="2024-01-01T00:00:00Z">',
    "<w:r><w:delText>old </w:delText></w:r></w:del>",
    "<w:r><w:t>world</w:t></w:r>",
    "</w:p></w:body></w:document>"
  ))
}

test_that(".docx_text_accept_changes keeps insertions and drops deletions", {
  p <- xml2::xml_find_first(.tc_doc(), ".//w:p")
  expect_equal(.docx_text_accept_changes(p), "Hello new world")
})

test_that(".docx_has_tracked_changes detects w:ins/w:del and is FALSE for a clean document", {
  expect_true(.docx_has_tracked_changes(.tc_doc()))

  clean <- xml2::read_xml(paste0(
    '<w:document ', .wns, '><w:body><w:p>',
    "<w:r><w:t>Hello world</w:t></w:r>",
    "</w:p></w:body></w:document>"
  ))
  expect_false(.docx_has_tracked_changes(clean))
})

test_that(".docx_check_tracked_changes errors only in \"error\" mode on a changed document", {
  doc <- .tc_doc()
  expect_silent(.docx_check_tracked_changes(doc, "accept"))
  expect_error(.docx_check_tracked_changes(doc, "error"), "tracked changes")
})
