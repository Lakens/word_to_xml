#' Parse a Mendeley citation
#'
#' Mendeley has used two different mechanisms. Legacy Mendeley Desktop
#' wrote a classic field code, `ADDIN CSL_CITATION {json}` (an older form
#' uses `ADDIN Mendeley Citation{UUID} CSL_CITATION {json}`), with the
#' same CSL-JSON shape Zotero uses. The current Mendeley Cite add-in does
#' not use field codes at all: it writes a Word content control
#' (`w:sdt`) whose `w:tag` value starts with `MENDELEY_CITATION_v3_`
#' followed by base64-encoded JSON, with the rendered citation text in
#' `w:sdtContent`.
#'
#' @param instr Concatenated field instruction text (for the legacy
#'   form), or `NA` when checking only the content-control form.
#' @return A parsed JSON list, or `NULL` if not a Mendeley citation.
#' @keywords internal
.mendeley_parse_legacy_citation <- function(instr) {
  if (!grepl("ADDIN\\s+(Mendeley\\s+Citation\\{[^}]*\\}\\s+)?CSL_CITATION", instr)) {
    return(NULL)
  }
  json_text <- sub(".*CSL_CITATION", "", instr)
  json_text <- .json_extract_first_object(json_text)
  if (is.null(json_text)) return(NULL)
  jsonlite::fromJSON(json_text, simplifyVector = FALSE)
}

#' Parse a Mendeley Cite content control (`w:sdt`)
#'
#' @param sdt_node An xml2 node for a `w:sdt` element.
#' @return A parsed JSON list, or `NULL` if this `w:sdt` is not a
#'   Mendeley Cite citation.
#' @keywords internal
.mendeley_parse_sdt_citation <- function(sdt_node) {
  tag_node <- xml2::xml_find_first(sdt_node, ".//w:tag")
  if (inherits(tag_node, "xml_missing")) return(NULL)

  tag_val <- xml2::xml_attr(tag_node, "val")
  if (is.na(tag_val) || !grepl("^MENDELEY_CITATION_v3_", tag_val)) {
    return(NULL)
  }

  b64 <- sub("^MENDELEY_CITATION_v3_", "", tag_val)
  decoded <- tryCatch(
    rawToChar(base64enc::base64decode(b64)),
    error = function(e) NA_character_
  )
  if (is.na(decoded)) return(NULL)

  tryCatch(jsonlite::fromJSON(decoded, simplifyVector = FALSE), error = function(e) NULL)
}

#' Is this `w:sdt` node a Mendeley Cite bibliography placeholder?
#' @param sdt_node An xml2 node for a `w:sdt` element.
#' @keywords internal
.mendeley_is_sdt_bibliography <- function(sdt_node) {
  tag_node <- xml2::xml_find_first(sdt_node, ".//w:tag")
  if (inherits(tag_node, "xml_missing")) return(FALSE)
  tag_val <- xml2::xml_attr(tag_node, "val")
  !is.na(tag_val) && identical(tag_val, "MENDELEY_BIBLIOGRAPHY")
}

#' Convert one Mendeley CSL citationItem to a JATS-shaped reference
#'
#' Mendeley's CSL-JSON uses the same `itemData` shape as Zotero's, so
#' this delegates to the Zotero converter.
#'
#' @param item_data The `itemData` element of one citation item.
#' @keywords internal
.mendeley_csl_to_ref <- function(item_data) {
  .zotero_csl_to_ref(item_data)
}
