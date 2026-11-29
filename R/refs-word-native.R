#' Parse Word's native bibliography sources (customXml)
#'
#' Distinct from Zotero/EndNote/Mendeley: Word's own References > Manage
#' Sources feature stores each source as a `<b:Source>` element under
#' `<b:Sources>` in a `customXml/item*.xml` part, using the
#' `http://schemas.openxmlformats.org/officeDocument/2006/bibliography`
#' namespace. Only fields confirmed against Microsoft's own
#' documentation are read (`Tag`, `SourceType`, `Title`, `Year`,
#' `Volume`, `Pages`, `JournalName`, and nested author names); a DOI,
#' URL, or publisher field name could not be confirmed from a real
#' populated example and is deliberately left unmapped rather than
#' guessed at.
#'
#' @param custom_xml A named list of `xml2::xml_document`, as returned
#'   by `.docx_read_parts()$custom_xml`.
#' @return A list of references in the shape `.zotero_csl_to_ref()`
#'   returns, or an empty list if no `customXml` part has a `b:Sources`
#'   root.
#' @keywords internal
.word_native_extract_refs <- function(custom_xml) {
  refs <- list()
  for (doc in custom_xml) {
    source_nodes <- xml2::xml_find_all(doc, ".//*[local-name()='Source']")
    for (s in source_nodes) {
      refs[[length(refs) + 1L]] <- .word_native_source_to_ref(s)
    }
  }
  refs
}

#' @keywords internal
.word_native_source_to_ref <- function(source_node) {
  text1 <- function(xpath) {
    node <- xml2::xml_find_first(source_node, xpath)
    if (inherits(node, "xml_missing")) NA_character_ else xml2::xml_text(node)
  }

  author_nodes <- xml2::xml_find_all(
    source_node, ".//*[local-name()='Author']//*[local-name()='Person']"
  )
  node_text_or_na <- function(node) {
    if (inherits(node, "xml_missing")) NA_character_ else xml2::xml_text(node)
  }
  authors <- lapply(author_nodes, function(p) {
    list(
      family = node_text_or_na(xml2::xml_find_first(p, "./*[local-name()='Last']")),
      given = node_text_or_na(xml2::xml_find_first(p, "./*[local-name()='First']")),
      literal = NA_character_
    )
  })

  pages <- .pages_split(text1(".//*[local-name()='Pages']"))

  list(
    authors = authors,
    title = text1(".//*[local-name()='Title']"),
    source = text1(".//*[local-name()='JournalName']"),
    year = text1(".//*[local-name()='Year']"),
    volume = text1(".//*[local-name()='Volume']"),
    issue = NA_character_,
    fpage = pages$fpage,
    lpage = pages$lpage,
    doi = NA_character_,
    url = NA_character_,
    publication_type = text1(".//*[local-name()='SourceType']")
  )
}

#' Does this field instruction cite Word's native bibliography feature?
#' @param instr Field instruction text.
#' @keywords internal
.word_native_is_citation_field <- function(instr) {
  grepl("^\\s*CITATION\\b", instr)
}
