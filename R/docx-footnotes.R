#' Extract footnotes and endnotes from a Word document
#'
#' `word/footnotes.xml` and `word/endnotes.xml` each store their note
#' content keyed by `w:id`, separately from the `w:footnoteReference`/
#' `w:endnoteReference` runs in `document.xml` that mark where each note
#' is cited. Word reserves IDs -1 and 0 for the separator and
#' continuation-separator notes shown at the top of a footnote area;
#' these carry no article content and are skipped.
#'
#' @param footnotes An `xml2::xml_document` for `word/footnotes.xml`, or
#'   `NULL` if the part is absent.
#' @param endnotes An `xml2::xml_document` for `word/endnotes.xml`, or
#'   `NULL` if the part is absent.
#' @return A list of notes, each `list(id, type, text)` where `type` is
#'   `"footnote"` or `"endnote"` and `id` is the `w:id` as a character
#'   scalar (used to match a `w:footnoteReference`/`w:endnoteReference`
#'   in the body).
#' @keywords internal
.docx_extract_notes <- function(footnotes, endnotes) {
  c(
    .docx_notes_from_part(footnotes, "footnote", "w:footnote"),
    .docx_notes_from_part(endnotes, "endnote", "w:endnote")
  )
}

#' @keywords internal
.docx_notes_from_part <- function(part, type, xpath) {
  if (is.null(part)) return(list())

  note_nodes <- xml2::xml_find_all(part, paste0(".//", xpath))
  notes <- list()
  for (n in note_nodes) {
    id <- xml2::xml_attr(n, "id")
    if (is.na(id) || as.numeric(id) < 1) next
    text <- trimws(.docx_text_accept_changes(n))
    if (!nzchar(text)) next
    notes[[length(notes) + 1L]] <- list(id = id, type = type, text = text)
  }
  notes
}

#' Find footnote/endnote reference IDs cited within a block of text
#'
#' @param node An xml2 node (typically a `w:p`) to search within.
#' @return A data frame-like list of `list(id, type)` for each
#'   `w:footnoteReference`/`w:endnoteReference` found, in document order.
#' @keywords internal
.docx_note_references_in <- function(node) {
  refs <- list()
  for (n in xml2::xml_find_all(node, ".//w:footnoteReference")) {
    refs[[length(refs) + 1L]] <- list(id = xml2::xml_attr(n, "id"), type = "footnote")
  }
  for (n in xml2::xml_find_all(node, ".//w:endnoteReference")) {
    refs[[length(refs) + 1L]] <- list(id = xml2::xml_attr(n, "id"), type = "endnote")
  }
  refs
}
