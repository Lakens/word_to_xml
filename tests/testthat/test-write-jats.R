test_that(".jats_build_article renders an empty title element, not the literal text 'NA', when title is NA", {
  article <- .jats_build_article(
    title = NA_character_, sections = list(), tables = list(), figures = list(),
    notes = list(), refs = list(),
    metadata = list(title = NA, last_modified_by = NA, created = NA, modified = NA)
  )

  title_node <- xml2::xml_find_first(article, ".//article-title")
  expect_equal(xml2::xml_text(title_node), "")
})

test_that(".jats_build_article renders an empty xlink:href, not 'NA', when a figure's media path could not be resolved", {
  article <- .jats_build_article(
    title = "T", sections = list(), tables = list(),
    figures = list(list(rel_id = "rId9", media_path = NA_character_, caption = NA_character_)),
    notes = list(), refs = list(),
    metadata = list(title = NA, last_modified_by = NA, created = NA, modified = NA)
  )

  graphic_node <- xml2::xml_find_first(article, ".//graphic")
  expect_equal(xml2::xml_attr(graphic_node, "xlink:href"), "")
})

test_that(".jats_build_article adds a fn-group entry per footnote/endnote", {
  article <- .jats_build_article(
    title = "T", sections = list(), tables = list(), figures = list(),
    notes = list(
      list(id = "1", type = "footnote", text = "A footnote."),
      list(id = "1", type = "endnote", text = "An endnote.")
    ),
    refs = list(),
    metadata = list(title = NA, last_modified_by = NA, created = NA, modified = NA)
  )

  fn_nodes <- xml2::xml_find_all(article, ".//fn")
  expect_length(fn_nodes, 2)
  expect_equal(xml2::xml_attr(fn_nodes[[1]], "id"), "footnote-1")
  expect_equal(xml2::xml_attr(fn_nodes[[2]], "id"), "endnote-1")
})

test_that(".jats_build_article records Word document metadata as custom-meta, not article metadata", {
  article <- .jats_build_article(
    title = "T", sections = list(), tables = list(), figures = list(), notes = list(),
    refs = list(),
    metadata = list(
      title = "T", last_modified_by = "J. Doe",
      created = "2020-01-01T00:00:00Z", modified = "2020-06-01T00:00:00Z"
    )
  )

  meta_names <- xml2::xml_text(xml2::xml_find_all(article, ".//custom-meta/meta-name"))
  expect_setequal(meta_names, c("word-last-modified-by", "word-created", "word-modified"))
})

test_that(".jats_build_article renders display equations as disp-formula and inline as inline-formula", {
  article <- .jats_build_article(
    title = "T", sections = list(), tables = list(), figures = list(),
    notes = list(), refs = list(),
    metadata = list(title = NA, last_modified_by = NA, created = NA, modified = NA),
    equations = list(
      list(mathml = '<math xmlns="http://www.w3.org/1998/Math/MathML"><mn>1</mn></math>', display = "block"),
      list(mathml = '<math xmlns="http://www.w3.org/1998/Math/MathML"><mi>x</mi></math>', display = "inline")
    )
  )

  expect_length(xml2::xml_find_all(article, ".//disp-formula"), 1)
  expect_length(xml2::xml_find_all(article, ".//inline-formula"), 1)
  math_node <- xml2::xml_find_first(
    article, ".//disp-formula/*[local-name()='math']"
  )
  expect_false(inherits(math_node, "xml_missing"))
})

test_that(".jats_build_article lists hyperlinks as ext-link entries in back matter", {
  article <- .jats_build_article(
    title = "T", sections = list(), tables = list(), figures = list(),
    notes = list(), refs = list(),
    metadata = list(title = NA, last_modified_by = NA, created = NA, modified = NA),
    links = list(list(href = "https://example.com/data", link_text = "our data"))
  )

  link_node <- xml2::xml_find_first(article, ".//back//ext-link")
  expect_equal(xml2::xml_text(link_node), "our data")
  expect_equal(xml2::xml_attr(link_node, "xlink:href"), "https://example.com/data")
})
