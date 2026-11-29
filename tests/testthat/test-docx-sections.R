.wns <- 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'

test_that(".docx_heading_style_levels resolves style IDs via w:name, not the ID itself", {
  # A localised template can give "heading 1" a styleId that doesn't look
  # like "Heading1" at all (e.g. the French Normal.dotm uses "Titre1").
  styles_xml <- xml2::read_xml(paste0(
    '<w:styles ', .wns, '>',
    '<w:style w:type="paragraph" w:styleId="Titre1">',
    '<w:name w:val="heading 1"/></w:style>',
    '<w:style w:type="paragraph" w:styleId="Normal">',
    '<w:name w:val="Normal"/></w:style>',
    "</w:styles>"
  ))

  levels <- .docx_heading_style_levels(styles_xml)

  expect_equal(unname(levels["Titre1"]), 1L)
  expect_true(is.na(levels["Normal"]))
})

test_that(".docx_style_id_for_name resolves a style name to its ID, case-insensitively", {
  styles_xml <- xml2::read_xml(paste0(
    '<w:styles ', .wns, '>',
    '<w:style w:type="paragraph" w:styleId="LegendeC">',
    '<w:name w:val="caption"/></w:style>',
    "</w:styles>"
  ))

  expect_equal(.docx_style_id_for_name(styles_xml, "Caption"), "LegendeC")
  expect_true(is.na(.docx_style_id_for_name(styles_xml, "Heading 1")))
  expect_true(is.na(.docx_style_id_for_name(NULL, "Caption")))
})

test_that(".docx_split_sections uses styles.xml to recognise headings regardless of style ID", {
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', .wns, '><w:body>',
    '<w:p><w:pPr><w:pStyle w:val="Titre1"/></w:pPr>',
    '<w:r><w:t>Introduction</w:t></w:r></w:p>',
    '<w:p><w:pPr><w:pStyle w:val="Normal"/></w:pPr>',
    '<w:r><w:t>Body text.</w:t></w:r></w:p>',
    "</w:body></w:document>"
  ))
  styles_xml <- xml2::read_xml(paste0(
    '<w:styles ', .wns, '>',
    '<w:style w:type="paragraph" w:styleId="Titre1">',
    '<w:name w:val="heading 1"/></w:style>',
    "</w:styles>"
  ))

  sections <- .docx_split_sections(document_xml, styles_xml)

  expect_length(sections, 1)
  expect_equal(sections[[1]]$title, "Introduction")
  expect_equal(sections[[1]]$paragraphs, "Body text.")
})

test_that(".docx_split_sections treats the whole body as one section without styles.xml", {
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', .wns, '><w:body>',
    '<w:p><w:pPr><w:pStyle w:val="Titre1"/></w:pPr>',
    '<w:r><w:t>Introduction</w:t></w:r></w:p>',
    "</w:body></w:document>"
  ))

  sections <- .docx_split_sections(document_xml, styles = NULL)

  expect_length(sections, 1)
  expect_true(is.na(sections[[1]]$title))
  expect_equal(sections[[1]]$paragraphs, "Introduction")
})

test_that(".docx_paragraph_starts_bibliography recognises Zotero, Mendeley, EndNote, and native fields", {
  field_p <- function(instr) {
    xml2::read_xml(paste0(
      '<w:p ', .wns, '><w:r><w:fldChar w:fldCharType="begin"/></w:r>',
      '<w:r><w:instrText xml:space="preserve">', instr, '</w:instrText></w:r>',
      "</w:p>"
    ))
  }

  expect_true(.docx_paragraph_starts_bibliography(
    field_p(' ADDIN ZOTERO_BIBL {"uncited":[]} CSL_BIBLIOGRAPHY ')
  ))
  expect_true(.docx_paragraph_starts_bibliography(
    field_p("ADDIN Mendeley Bibliography CSL_BIBLIOGRAPHY ")
  ))
  expect_true(.docx_paragraph_starts_bibliography(field_p(" ADDIN EN.REFLIST ")))
  expect_true(.docx_paragraph_starts_bibliography(field_p(" BIBLIOGRAPHY \\l 1033 ")))

  plain_p <- xml2::read_xml(paste0(
    '<w:p ', .wns, '><w:r><w:t>Ordinary text.</w:t></w:r></w:p>'
  ))
  expect_false(.docx_paragraph_starts_bibliography(plain_p))
})

test_that(".docx_split_sections excludes a bibliography field's paragraph and everything after it in the same section", {
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', .wns, '><w:body>',
    '<w:p><w:pPr><w:pStyle w:val="Heading1"/></w:pPr><w:r><w:t>References</w:t></w:r></w:p>',
    '<w:p><w:r><w:fldChar w:fldCharType="begin"/></w:r>',
    '<w:r><w:instrText xml:space="preserve"> ADDIN ZOTERO_BIBL {} CSL_BIBLIOGRAPHY </w:instrText></w:r>',
    '<w:r><w:fldChar w:fldCharType="separate"/></w:r>',
    "<w:r><w:t>Smith, J. (2020). First reference.</w:t></w:r></w:p>",
    "<w:p><w:r><w:t>Doe, A. (2021). Second reference, its own plain paragraph.</w:t></w:r></w:p>",
    "</w:body></w:document>"
  ))
  styles_xml <- xml2::read_xml(paste0(
    '<w:styles ', .wns, '><w:style w:type="paragraph" w:styleId="Heading1">',
    '<w:name w:val="heading 1"/></w:style></w:styles>'
  ))

  sections <- .docx_split_sections(document_xml, styles_xml)

  expect_length(sections, 1)
  expect_equal(sections[[1]]$title, "References")
  expect_length(sections[[1]]$paragraphs, 0)
})

test_that(".docx_split_sections keeps body text before a bibliography and resumes normally after the next heading", {
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', .wns, '><w:body>',
    '<w:p><w:pPr><w:pStyle w:val="Heading1"/></w:pPr><w:r><w:t>Discussion</w:t></w:r></w:p>',
    "<w:p><w:r><w:t>Some discussion text.</w:t></w:r></w:p>",
    '<w:p><w:pPr><w:pStyle w:val="Heading1"/></w:pPr><w:r><w:t>References</w:t></w:r></w:p>',
    '<w:p><w:r><w:fldChar w:fldCharType="begin"/></w:r>',
    '<w:r><w:instrText xml:space="preserve"> ADDIN EN.REFLIST </w:instrText></w:r>',
    "<w:r><w:t>Smith, J. (2020). A reference.</w:t></w:r></w:p>",
    '<w:p><w:pPr><w:pStyle w:val="Heading1"/></w:pPr><w:r><w:t>Appendix</w:t></w:r></w:p>',
    "<w:p><w:r><w:t>Appendix text.</w:t></w:r></w:p>",
    "</w:body></w:document>"
  ))
  styles_xml <- xml2::read_xml(paste0(
    '<w:styles ', .wns, '><w:style w:type="paragraph" w:styleId="Heading1">',
    '<w:name w:val="heading 1"/></w:style></w:styles>'
  ))

  sections <- .docx_split_sections(document_xml, styles_xml)

  expect_length(sections, 3)
  expect_equal(sections[[1]]$title, "Discussion")
  expect_equal(sections[[1]]$paragraphs, "Some discussion text.")
  expect_equal(sections[[2]]$title, "References")
  expect_length(sections[[2]]$paragraphs, 0)
  expect_equal(sections[[3]]$title, "Appendix")
  expect_equal(sections[[3]]$paragraphs, "Appendix text.")
})
