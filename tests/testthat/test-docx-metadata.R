test_that(".docx_extract_metadata reads core.xml fields", {
  core_xml <- xml2::read_xml(paste0(
    '<cp:coreProperties ',
    'xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties" ',
    'xmlns:dc="http://purl.org/dc/elements/1.1/" ',
    'xmlns:dcterms="http://purl.org/dc/terms/">',
    "<dc:title>My Paper</dc:title>",
    "<cp:lastModifiedBy>Jane Doe</cp:lastModifiedBy>",
    '<dcterms:created xsi:type="dcterms:W3CDTF" ',
    'xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">2020-01-01T00:00:00Z</dcterms:created>',
    '<dcterms:modified xsi:type="dcterms:W3CDTF" ',
    'xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">2020-06-01T00:00:00Z</dcterms:modified>',
    "</cp:coreProperties>"
  ))

  meta <- .docx_extract_metadata(core_xml, NULL)

  expect_equal(meta$title, "My Paper")
  expect_equal(meta$last_modified_by, "Jane Doe")
  expect_equal(meta$created, "2020-01-01T00:00:00Z")
  expect_equal(meta$modified, "2020-06-01T00:00:00Z")
})

test_that(".docx_extract_metadata returns NA fields when core.xml is absent", {
  meta <- .docx_extract_metadata(NULL, NULL)

  expect_true(is.na(meta$title))
  expect_true(is.na(meta$last_modified_by))
  expect_true(is.na(meta$created))
  expect_true(is.na(meta$modified))
})
