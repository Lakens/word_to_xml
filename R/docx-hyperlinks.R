#' Extract hyperlinks from a Word document
#'
#' A `w:hyperlink` run only carries an `r:id` pointing into
#' `word/_rels/document.xml.rels`; the visible text alone never carries
#' the actual URL, so the relationship part must be resolved to recover
#' it. An internal hyperlink (a cross-reference to a bookmark elsewhere
#' in the same document, `w:anchor` instead of `r:id`) has no URL to
#' resolve and is skipped here.
#'
#' @param document An `xml2::xml_document` for `word/document.xml`.
#' @param relationships A named list mapping relationship ID to target,
#'   as returned by `.docx_read_relationships()`.
#' @return A list of links, each `list(href, link_text)`.
#' @keywords internal
.docx_extract_hyperlinks <- function(document, relationships) {
  hyperlink_nodes <- xml2::xml_find_all(document, ".//w:hyperlink[@r:id]")

  links <- list()
  for (h in hyperlink_nodes) {
    rel_id <- xml2::xml_attr(h, "id")
    href <- relationships[[rel_id]]
    if (is.null(href)) next
    link_text <- trimws(xml2::xml_text(h))
    links[[length(links) + 1L]] <- list(
      href = href,
      link_text = if (nzchar(link_text)) link_text else NA_character_
    )
  }
  links
}
