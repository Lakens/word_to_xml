#' Extract tables from a Word document
#'
#' Reads each `w:tbl`, expanding `w:gridSpan` (column merge) and
#' `w:vMerge` (row merge) so that the resulting grid has one entry per
#' visual cell: a merged cell's text is repeated into every cell position
#' it visually covers, rather than being emitted once with a `colspan`/
#' `rowspan` attribute. This keeps the grid rectangular, which is
#' simplest for `.jats_build_article()` to render.
#'
#' A table's caption is conventionally the paragraph immediately above
#' it (unlike a figure caption, which Word places below), styled
#' `Caption`.
#'
#' @param document An `xml2::xml_document` for `word/document.xml`.
#' @param caption_style_id The `w:styleId` that resolves to Word's
#'   `Caption` style (see `.docx_style_id_for_name()`), or `NA` if the
#'   style is absent.
#' @return A list of tables, each `list(rows, caption)` where `rows` is
#'   a list of character vectors (one per row, all the same length) and
#'   `caption` is the caption text or `NA_character_`.
#' @keywords internal
.docx_extract_tables <- function(document, caption_style_id = NA_character_) {
  body_children <- xml2::xml_find_all(document, ".//w:body/*")

  tables <- list()
  for (i in seq_along(body_children)) {
    node <- body_children[[i]]
    if (!identical(xml2::xml_name(node), "tbl")) next

    caption <- if (i > 1) {
      .docx_paragraph_caption(body_children[[i - 1L]], caption_style_id)
    } else {
      NA_character_
    }

    grid <- .docx_table_to_grid(node)
    grid$caption <- caption
    tables[[length(tables) + 1L]] <- grid
  }

  tables
}

#' @keywords internal
.docx_table_to_grid <- function(tbl_node) {
  row_nodes <- xml2::xml_find_all(tbl_node, "./w:tr")

  rows <- lapply(row_nodes, function(tr) {
    cell_nodes <- xml2::xml_find_all(tr, "./w:tc")
    cells <- character(0)
    for (tc in cell_nodes) {
      text <- .docx_text_accept_changes(tc)
      span_node <- xml2::xml_find_first(tc, ".//w:gridSpan")
      span <- if (inherits(span_node, "xml_missing")) {
        1L
      } else {
        as.integer(xml2::xml_attr(span_node, "val"))
      }
      is_continuation <- .docx_tc_vmerge_continues(tc)
      cells <- c(cells, rep(list(list(text = text, vmerge_continue = is_continuation)), span))
    }
    cells
  })

  # A vMerge continuation cell has no text of its own: it repeats the
  # text of the cell directly above it in the same column.
  for (r in seq_along(rows)) {
    for (c in seq_along(rows[[r]])) {
      if (isTRUE(rows[[r]][[c]]$vmerge_continue) && r > 1 && c <= length(rows[[r - 1L]])) {
        rows[[r]][[c]]$text <- rows[[r - 1L]][[c]]$text
      }
    }
  }

  rows <- lapply(rows, function(row) vapply(row, function(cell) cell$text, character(1)))

  list(rows = rows)
}

#' Does this table cell continue a vertical merge from the row above?
#'
#' The first cell of a vertically merged group has `w:vMerge` absent or
#' `w:val="restart"`; every cell below it that continues the merge has
#' `w:vMerge` with no `val` attribute (which defaults to `"continue"`)
#' or `w:val="continue"` explicitly.
#'
#' @param tc A `w:tc` xml2 node.
#' @keywords internal
.docx_tc_vmerge_continues <- function(tc) {
  vmerge_node <- xml2::xml_find_first(tc, ".//w:vMerge")
  if (inherits(vmerge_node, "xml_missing")) return(FALSE)
  val <- xml2::xml_attr(vmerge_node, "val")
  is.na(val) || identical(val, "continue")
}
