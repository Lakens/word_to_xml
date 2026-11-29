#' Extract all references from a Word document
#'
#' Tries each supported citation manager's field-code format in turn
#' (Zotero, legacy Mendeley field codes, Mendeley Cite content controls,
#' EndNote), then Word's own native bibliography feature
#' (`customXml` source records, cited via `CITATION` fields). If no
#' recognised citation-manager data is found anywhere in the document,
#' falls back to parsing the rendered bibliography section as plain
#' text, which produces lower-confidence results (see
#' `.fallback_parse_reference_list()`).
#'
#' @param document An `xml2::xml_document` for `word/document.xml`.
#' @param custom_xml A named list of `xml2::xml_document` for any
#'   `customXml/item*.xml` parts, as returned by
#'   `.docx_read_parts()$custom_xml`. Used only for Word's native
#'   bibliography feature.
#' @param bibliography_lines Character vector of rendered bibliography
#'   lines, used only by the fallback path.
#' @return A list of references in the common shape produced by
#'   `.zotero_csl_to_ref()` / `.endnote_record_to_ref()`.
#' @keywords internal
.refs_extract_all <- function(document, custom_xml = list(), bibliography_lines = character(0)) {
  fields <- .docx_find_fields(document)
  sdt_nodes <- xml2::xml_find_all(document, ".//w:sdt")

  refs <- list()
  has_word_native_citation <- FALSE

  for (f in fields) {
    csl <- .zotero_parse_citation(f$instr)
    if (!is.null(csl)) {
      refs <- c(refs, .refs_from_csl_citation_items(csl, .zotero_csl_to_ref))
      next
    }

    csl <- .mendeley_parse_legacy_citation(f$instr)
    if (!is.null(csl)) {
      refs <- c(refs, .refs_from_csl_citation_items(csl, .mendeley_csl_to_ref))
      next
    }

    endnote_xml <- .endnote_parse_citation(f$instr, f$begin_node)
    if (!is.null(endnote_xml)) {
      records <- xml2::xml_find_all(endnote_xml, ".//Cite/record")
      refs <- c(refs, lapply(records, .endnote_record_to_ref))
      next
    }

    if (.word_native_is_citation_field(f$instr)) {
      has_word_native_citation <- TRUE
    }
  }

  for (sdt in sdt_nodes) {
    csl <- .mendeley_parse_sdt_citation(sdt)
    if (!is.null(csl)) {
      refs <- c(refs, .refs_from_csl_citation_items(csl, .mendeley_csl_to_ref))
    }
  }

  if (has_word_native_citation) {
    refs <- c(refs, .word_native_extract_refs(custom_xml))
  }

  refs <- .refs_deduplicate(refs)

  if (length(refs) == 0 && length(bibliography_lines) > 0) {
    refs <- .fallback_parse_reference_list(bibliography_lines)
  }

  refs
}

#' Convert a CSL citation field's `citationItems` to reference list(s)
#' @param csl Parsed CSL-JSON citation object (has `citationItems`).
#' @param converter Function taking one `itemData` and returning a
#'   reference list (`.zotero_csl_to_ref` or `.mendeley_csl_to_ref`).
#' @keywords internal
.refs_from_csl_citation_items <- function(csl, converter) {
  items <- csl[["citationItems"]]
  if (is.null(items)) return(list())
  lapply(items, function(item) converter(item[["itemData"]]))
}

#' Remove duplicate references (the same work cited more than once)
#'
#' Citations are extracted once per in-text occurrence, so the same
#' reference typically appears many times. Deduplicates on DOI when
#' present, otherwise on normalised title + year.
#' @param refs List of reference lists.
#' @keywords internal
.refs_deduplicate <- function(refs) {
  if (length(refs) == 0) return(refs)

  keys <- vapply(refs, function(r) {
    if (!is.na(r$doi) && nzchar(r$doi)) {
      paste0("doi:", tolower(r$doi))
    } else {
      paste0("ty:", tolower(trimws(r$title %||% "")), "|", r$year %||% "")
    }
  }, character(1))

  refs[!duplicated(keys)]
}
