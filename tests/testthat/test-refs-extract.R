.wns <- 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
.bns <- 'xmlns:b="http://schemas.openxmlformats.org/officeDocument/2006/bibliography"'

test_that(".refs_extract_all reads Word's native bibliography when a CITATION field is found", {
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', .wns, '><w:body><w:p>',
    "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r>",
    '<w:r><w:instrText xml:space="preserve"> CITATION Smith2020 \\l 1033 </w:instrText></w:r>',
    "<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>",
    "<w:r><w:t>(Smith, 2020)</w:t></w:r>",
    "<w:r><w:fldChar w:fldCharType=\"end\"/></w:r>",
    "</w:p></w:body></w:document>"
  ))
  item1 <- xml2::read_xml(paste0(
    '<b:Sources ', .bns, "><b:Source><b:Tag>Smith2020</b:Tag>",
    "<b:SourceType>JournalArticle</b:SourceType>",
    "<b:Title>A Study</b:Title><b:Year>2020</b:Year>",
    "</b:Source></b:Sources>"
  ))

  refs <- .refs_extract_all(document_xml, custom_xml = list(item1 = item1))

  expect_length(refs, 1)
  expect_equal(refs[[1]]$title, "A Study")
})

test_that(".refs_extract_all does not read customXml when no CITATION field is present", {
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', .wns, '><w:body><w:p><w:r><w:t>No citations here.</w:t></w:r></w:p></w:body></w:document>'
  ))
  item1 <- xml2::read_xml(paste0(
    '<b:Sources ', .bns, "><b:Source><b:Tag>Smith2020</b:Tag>",
    "<b:Title>Unrelated source</b:Title></b:Source></b:Sources>"
  ))

  refs <- .refs_extract_all(document_xml, custom_xml = list(item1 = item1))

  expect_length(refs, 0)
})

test_that(".refs_extract_all falls back to parsing rendered bibliography text", {
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', .wns, '><w:body><w:p><w:r><w:t>No citations here.</w:t></w:r></w:p></w:body></w:document>'
  ))

  refs <- .refs_extract_all(
    document_xml,
    bibliography_lines = "Doe, J. (2020). A study. Example Journal, 10(2), 1-5."
  )

  expect_length(refs, 1)
  expect_true(isTRUE(refs[[1]]$low_confidence))
})
