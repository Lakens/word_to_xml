#' Parse an EndNote citation field
#'
#' EndNote stores citation data as a custom `<EndNote><Cite>...</Cite>
#' </EndNote>` XML payload, in one of two encodings: entity-escaped XML
#' directly in the instruction text (`ADDIN EN.CITE`), or base64 inside a
#' `w:fldData` blob attached to the field's begin marker (an outer
#' `ADDIN EN.CITE` field wrapping an inner `ADDIN EN.CITE.DATA` field).
#' Both encodings can appear in the same document.
#'
#' The `<Cite>` element's direct `<Pages>` child is the in-text citation
#' locator (e.g. a pinpoint page cited at this spot), which is distinct
#' from the `<pages>` field inside each `<record>`, the reference's own
#' page range in the source.
#'
#' @param instr Concatenated field instruction text.
#' @param begin_node The field's begin `w:fldChar` node (for the
#'   `w:fldData` fallback).
#' @return A parsed `xml2::xml_document` for the `<EndNote>` payload, or
#'   `NULL` if this is not an EndNote citation field.
#' @keywords internal
.endnote_parse_citation <- function(instr, begin_node = NULL) {
  if (!grepl("ADDIN\\s+EN\\.CITE", instr)) {
    return(NULL)
  }

  xml_text <- NULL

  inline_start <- regexpr("<EndNote>", instr, fixed = TRUE)
  if (inline_start != -1) {
    xml_text <- substr(instr, inline_start, nchar(instr))
    end_pos <- regexpr("</EndNote>", xml_text, fixed = TRUE)
    if (end_pos != -1) {
      xml_text <- substr(xml_text, 1, end_pos + nchar("</EndNote>") - 1)
    }
  }

  if (is.null(xml_text) && !is.null(begin_node)) {
    decoded <- .docx_field_data_text(begin_node)
    if (!is.na(decoded) && grepl("<EndNote>", decoded, fixed = TRUE)) {
      xml_text <- decoded
    }
  }

  if (is.null(xml_text)) return(NULL)

  tryCatch(xml2::read_xml(xml_text), error = function(e) NULL)
}

#' Is this field instruction an EndNote bibliography field?
#' @param instr Field instruction text.
#' @keywords internal
.endnote_is_reflist <- function(instr) {
  grepl("ADDIN\\s+EN\\.REFLIST", instr)
}

#' Convert one EndNote `<record>` node to a JATS-shaped reference
#'
#' @param record An xml2 node for `<EndNote><Cite><record>`.
#' @return A list in the same shape as `.zotero_csl_to_ref()` returns.
#' @keywords internal
.endnote_record_to_ref <- function(record) {
  author_nodes <- xml2::xml_find_all(
    record, ".//contributors/authors/author"
  )
  authors <- lapply(author_nodes, function(a) {
    full <- xml2::xml_text(a)
    parts <- strsplit(full, ",\\s*")[[1]]
    list(
      family = parts[1] %||% NA_character_,
      given = if (length(parts) > 1) parts[2] else NA_character_,
      literal = NA_character_
    )
  })

  xml_text1 <- function(xpath) {
    node <- xml2::xml_find_first(record, xpath)
    if (inherits(node, "xml_missing")) NA_character_ else xml2::xml_text(node)
  }

  list(
    authors = authors,
    title = xml_text1(".//titles/title"),
    source = xml_text1(".//titles/secondary-title"),
    year = xml_text1(".//dates/year"),
    volume = xml_text1(".//volume"),
    issue = xml_text1(".//number"),
    fpage = .pages_split(xml_text1(".//pages"))$fpage,
    lpage = .pages_split(xml_text1(".//pages"))$lpage,
    doi = xml_text1(".//electronic-resource-num"),
    publication_type = xml_text1(".//ref-type/@name"),
    url = xml_text1(".//urls/related-urls/url")
  )
}
