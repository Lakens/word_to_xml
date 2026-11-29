.wns <- 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
.ans <- 'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"'
.rns <- 'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'

.make_docx_with_image <- function(dir, caption_para = "") {
  dir.create(file.path(dir, "word", "_rels"), recursive = TRUE)

  document_xml <- paste0(
    '<w:document ', .wns, ' ', .ans, ' ', .rns, '><w:body>',
    '<w:p><w:r><w:drawing><a:blip r:embed="rId1"/></w:drawing></w:r></w:p>',
    caption_para,
    "</w:body></w:document>"
  )
  writeLines(document_xml, file.path(dir, "word", "document.xml"))

  rels_xml <- paste0(
    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
    '<Relationship Id="rId1" Type="image" Target="media/image1.png"/>',
    "</Relationships>"
  )
  writeLines(rels_xml, file.path(dir, "word", "_rels", "document.xml.rels"))

  docx_path <- file.path(dir, "test.docx")
  old_wd <- setwd(dir)
  utils::zip(docx_path, files = "word", flags = "-rq")
  setwd(old_wd)
  docx_path
}

test_that(".docx_extract_figures resolves the image relationship to its media path", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  docx_path <- .make_docx_with_image(dir)
  document_xml <- xml2::read_xml(file.path(dir, "word", "document.xml"))

  figures <- .docx_extract_figures(document_xml, docx_path)

  expect_length(figures, 1)
  expect_equal(figures[[1]]$media_path, "word/media/image1.png")
  expect_true(is.na(figures[[1]]$caption))
})

test_that(".docx_extract_figures reads a caption from the following Caption-styled paragraph", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  caption_para <- paste0(
    '<w:p><w:pPr><w:pStyle w:val="FigCaption"/></w:pPr>',
    '<w:r><w:t>Figure 1. A plot.</w:t></w:r></w:p>'
  )
  docx_path <- .make_docx_with_image(dir, caption_para)
  document_xml <- xml2::read_xml(file.path(dir, "word", "document.xml"))

  figures <- .docx_extract_figures(document_xml, docx_path, caption_style_id = "FigCaption")

  expect_equal(figures[[1]]$caption, "Figure 1. A plot.")
})
