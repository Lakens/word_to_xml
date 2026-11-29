#' Convert a Word document to JATS XML
#'
#' Reads a `.docx` manuscript and produces a JATS XML document covering
#' the title, section headings, body text, tables, figures, footnotes/
#' endnotes, and reference list. References are read from whichever
#' citation manager (Zotero, EndNote, Mendeley, or Word's own native
#' bibliography feature) wrote citation data into the document; if none
#' is found, the rendered bibliography text is parsed as a fallback
#' (see `.fallback_parse_reference_list()`), and the resulting entries
#' are marked as low-confidence in the output.
#'
#' The manuscript's title is read from the body text (the first section
#' heading), not from `docProps/core.xml`: no part of a .docx reliably
#' identifies the paper's actual author list (`dc:creator` names
#' whoever last saved the file, not the authors), so author/affiliation
#' extraction is not attempted. Core/app document properties are read
#' only as a fallback title and as provenance information, recorded in
#' the output as a `<custom-meta-group>`.
#'
#' Hyperlinks (`w:hyperlink`) are resolved through
#' `word/_rels/document.xml.rels` to their target URL.
#'
#' @param path Path to the input `.docx` file.
#' @param output_path Path to write the JATS XML to. If `NULL` (the
#'   default), the XML is returned as a string instead of being written.
#' @param bibliography_lines Character vector of rendered bibliography
#'   lines to use for fallback reference parsing, if the document has no
#'   recognised citation manager field codes. Optional.
#' @param on_tracked_changes One of `"accept"` (the default), which
#'   converts the document as though all tracked changes were accepted
#'   (insertions kept, deletions dropped), or `"error"`, which stops
#'   with an error if the document has any unresolved tracked change.
#' @return If `output_path` is `NULL`, the JATS XML as a single
#'   character string. Otherwise, `output_path`, invisibly.
#' @export
word_to_jats <- function(path, output_path = NULL, bibliography_lines = character(0),
                          on_tracked_changes = c("accept", "error")) {
  on_tracked_changes <- match.arg(on_tracked_changes)

  parts <- .docx_read_parts(path)
  if (is.null(parts$document)) {
    stop("Could not read word/document.xml from: ", path)
  }
  .docx_check_tracked_changes(parts$document, on_tracked_changes)

  metadata <- .docx_extract_metadata(parts$core_props, parts$app_props)
  sections <- .docx_split_sections(parts$document, parts$styles)
  title <- if (length(sections) > 0) sections[[1]]$title else metadata$title

  caption_style_id <- .docx_style_id_for_name(parts$styles, "Caption")
  tables <- .docx_extract_tables(parts$document, caption_style_id)
  figures <- .docx_extract_figures(parts$document, path, caption_style_id)
  notes <- .docx_extract_notes(parts$footnotes, parts$endnotes)
  refs <- .refs_extract_all(parts$document, parts$custom_xml, bibliography_lines)
  relationships <- .docx_read_relationships(path)
  links <- .docx_extract_hyperlinks(parts$document, relationships)
  equations <- .docx_extract_equations(parts$document)

  article <- .jats_build_article(
    title, sections, tables, figures, notes, refs, metadata, links = links, equations = equations
  )
  xml_string <- as.character(article)

  if (is.null(output_path)) {
    return(xml_string)
  }

  xml2::write_xml(article, output_path)
  invisible(output_path)
}
