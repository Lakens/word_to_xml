#' Locate complex field codes in a Word document
#'
#' Word stores a "complex field" (as opposed to the simpler `w:fldSimple`)
#' as a run sequence: a begin marker (`w:fldChar w:fldCharType="begin"`),
#' one or more instruction runs (`w:instrText`), a separate marker
#' (`w:fldCharType="separate"`), the displayed result runs, and an end
#' marker (`w:fldCharType="end"`). Citation managers (Zotero, EndNote,
#' legacy Mendeley) all use this mechanism. Word splits the instruction
#' text across multiple `w:instrText` runs whenever formatting changes
#' inside it, so all instruction runs between begin and separate must be
#' concatenated, not just the first one.
#'
#' @param document An `xml2::xml_document` for `word/document.xml`.
#' @return A list of fields, each a list with `instr` (the concatenated
#'   instruction text), `begin_node` (the begin `w:fldChar` node, which
#'   carries any `w:fldData` child), and `result_nodes` (the display runs
#'   between separate and end).
#' @keywords internal
.docx_find_fields <- function(document) {
  all_runs <- xml2::xml_find_all(document, ".//w:r")

  fields <- list()
  state <- "outside"
  current_instr <- character(0)
  current_begin <- NULL
  current_result <- list()

  for (run in all_runs) {
    fld_char <- xml2::xml_find_first(run, "./w:fldChar")
    instr_text <- xml2::xml_find_first(run, "./w:instrText")

    if (!inherits(fld_char, "xml_missing")) {
      type <- xml2::xml_attr(fld_char, "fldCharType")
      if (identical(type, "begin")) {
        state <- "instr"
        current_instr <- character(0)
        current_begin <- fld_char
        current_result <- list()
      } else if (identical(type, "separate")) {
        state <- "result"
      } else if (identical(type, "end")) {
        if (state %in% c("instr", "result") && length(current_instr) > 0) {
          fields[[length(fields) + 1]] <- list(
            instr = paste0(current_instr, collapse = ""),
            begin_node = current_begin,
            result_nodes = current_result
          )
        }
        state <- "outside"
        current_instr <- character(0)
        current_begin <- NULL
        current_result <- list()
      }
      next
    }

    if (state == "instr" && !inherits(instr_text, "xml_missing")) {
      current_instr <- c(current_instr, xml2::xml_text(instr_text))
    } else if (state == "result") {
      current_result[[length(current_result) + 1]] <- run
    }
  }

  fields
}

#' Extract base64 field data attached to a field's begin marker
#'
#' EndNote sometimes stores its citation XML as base64 inside a
#' `w:fldData` child of the begin `w:fldChar`, instead of as entity-escaped
#' text in `w:instrText`.
#'
#' @param begin_node The begin `w:fldChar` xml2 node.
#' @return Decoded character string, or `NA_character_` if no `w:fldData`
#'   child is present.
#' @keywords internal
.docx_field_data_text <- function(begin_node) {
  if (is.null(begin_node)) return(NA_character_)
  fld_data <- xml2::xml_find_first(begin_node, "./w:fldData")
  if (inherits(fld_data, "xml_missing")) return(NA_character_)
  raw <- xml2::xml_text(fld_data)
  decoded <- base64enc::base64decode(raw)
  rawToChar(decoded)
}
