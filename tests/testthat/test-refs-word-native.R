.bns <- 'xmlns:b="http://schemas.openxmlformats.org/officeDocument/2006/bibliography"'

test_that(".word_native_extract_refs reads a Source record from customXml", {
  item1 <- xml2::read_xml(paste0(
    '<b:Sources ', .bns, '><b:Source><b:Tag>Smith2020</b:Tag>',
    "<b:SourceType>JournalArticle</b:SourceType>",
    "<b:Title>A Study</b:Title><b:Year>2020</b:Year>",
    "<b:JournalName>Journal of Things</b:JournalName>",
    "<b:Volume>5</b:Volume><b:Pages>10-20</b:Pages>",
    "<b:Author><b:Author><b:NameList>",
    "<b:Person><b:Last>Smith</b:Last><b:First>Jane</b:First></b:Person>",
    "</b:NameList></b:Author></b:Author>",
    "</b:Source></b:Sources>"
  ))

  refs <- .word_native_extract_refs(list(item1 = item1))

  expect_length(refs, 1)
  expect_equal(refs[[1]]$title, "A Study")
  expect_equal(refs[[1]]$source, "Journal of Things")
  expect_equal(refs[[1]]$year, "2020")
  expect_equal(refs[[1]]$volume, "5")
  expect_equal(refs[[1]]$fpage, "10")
  expect_equal(refs[[1]]$lpage, "20")
  expect_equal(refs[[1]]$publication_type, "JournalArticle")
  expect_equal(refs[[1]]$authors[[1]]$family, "Smith")
  expect_equal(refs[[1]]$authors[[1]]$given, "Jane")
  # DOI/URL/Publisher field names in Word's native bibliography schema
  # could not be confirmed against a real populated example, so they
  # are deliberately left unmapped rather than guessed at.
  expect_true(is.na(refs[[1]]$doi))
  expect_true(is.na(refs[[1]]$url))
})

test_that(".word_native_extract_refs returns an empty list when no Source is present", {
  item1 <- xml2::read_xml(paste0('<b:Sources ', .bns, "/>"))

  expect_length(.word_native_extract_refs(list(item1 = item1)), 0)
})

test_that(".word_native_is_citation_field recognises a CITATION field instruction", {
  expect_true(.word_native_is_citation_field(" CITATION Smith2020 \\l 1033 "))
  expect_false(.word_native_is_citation_field(" ADDIN ZOTERO_ITEM CSL_CITATION {}"))
})
