#' Read a node's text, excluding deleted tracked-change content
#'
#' Plain `xml2::xml_text()` walks every descendant text node regardless
#' of tag name, which silently includes `w:delText` (text inside a
#' `w:del` tracked deletion) alongside ordinary `w:t` text. For a
#' manuscript with unresolved tracked changes, that corrupts the
#' extracted text by including words the author deleted. This instead
#' concatenates only `w:t` and `w:delText` is never included; inserted
#' text (`w:ins`) is ordinary `w:t` and so is kept, matching an
#' accept-all policy on tracked changes.
#'
#' @param node An xml2 node.
#' @return A character scalar, the node's text with deletions excluded.
#' @keywords internal
.docx_text_accept_changes <- function(node) {
  text_nodes <- xml2::xml_find_all(node, ".//w:t")
  paste0(vapply(text_nodes, xml2::xml_text, character(1)), collapse = "")
}

#' Does this document have any unresolved tracked changes?
#'
#' @param document An `xml2::xml_document` for `word/document.xml`.
#' @return `TRUE` if any `w:ins`, `w:del`, `w:pPrChange`, or
#'   `w:rPrChange` element is present.
#' @keywords internal
.docx_has_tracked_changes <- function(document) {
  nodes <- xml2::xml_find_first(
    document, ".//w:ins | .//w:del | .//w:pPrChange | .//w:rPrChange"
  )
  !inherits(nodes, "xml_missing")
}

#' Apply the package's tracked-changes policy to a document
#'
#' `word_to_jats()` defaults to converting a document as though all
#' tracked changes were accepted (insertions kept, deletions dropped),
#' since `.docx_text_accept_changes()` already does this at the text
#' level. When `on_tracked_changes = "error"`, a document with any
#' unresolved tracked change is rejected instead, for callers who want
#' to require a clean, reviewed manuscript rather than silently
#' resolving it.
#'
#' @param document An `xml2::xml_document` for `word/document.xml`.
#' @param on_tracked_changes One of `"accept"` (the default) or
#'   `"error"`.
#' @return Invisibly `NULL`. Called for its side effect of raising an
#'   error when `on_tracked_changes = "error"` and changes are found.
#' @keywords internal
.docx_check_tracked_changes <- function(document, on_tracked_changes) {
  if (identical(on_tracked_changes, "error") && .docx_has_tracked_changes(document)) {
    stop(
      "Document has unresolved tracked changes. Accept or reject them in ",
      "Word first, or call word_to_jats() with on_tracked_changes = \"accept\" ",
      "to convert as though all changes were accepted."
    )
  }
  invisible(NULL)
}
