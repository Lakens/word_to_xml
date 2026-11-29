.wns <- 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'

test_that(".docx_extract_notes reads footnotes and endnotes, skipping separator IDs", {
  footnotes_xml <- xml2::read_xml(paste0(
    '<w:footnotes ', .wns, '>',
    '<w:footnote w:id="-1" w:type="separator"/>',
    '<w:footnote w:id="0" w:type="continuationSeparator"/>',
    '<w:footnote w:id="1"><w:p><w:r><w:t>A real footnote.</w:t></w:r></w:p></w:footnote>',
    "</w:footnotes>"
  ))
  endnotes_xml <- xml2::read_xml(paste0(
    '<w:endnotes ', .wns, '>',
    '<w:endnote w:id="-1" w:type="separator"/>',
    '<w:endnote w:id="1"><w:p><w:r><w:t>A real endnote.</w:t></w:r></w:p></w:endnote>',
    "</w:endnotes>"
  ))

  notes <- .docx_extract_notes(footnotes_xml, endnotes_xml)

  expect_length(notes, 2)
  expect_equal(notes[[1]]$type, "footnote")
  expect_equal(notes[[1]]$text, "A real footnote.")
  expect_equal(notes[[2]]$type, "endnote")
  expect_equal(notes[[2]]$text, "A real endnote.")
})

test_that(".docx_extract_notes returns an empty list when both parts are absent", {
  expect_length(.docx_extract_notes(NULL, NULL), 0)
})

test_that(".docx_note_references_in finds footnote and endnote reference IDs", {
  p <- xml2::read_xml(paste0(
    '<w:p ', .wns, '><w:r><w:t>Text</w:t><w:footnoteReference w:id="1"/></w:r>',
    '<w:r><w:endnoteReference w:id="2"/></w:r></w:p>'
  ))

  refs <- .docx_note_references_in(p)

  expect_length(refs, 2)
  expect_equal(refs[[1]], list(id = "1", type = "footnote"))
  expect_equal(refs[[2]], list(id = "2", type = "endnote"))
})
