#' Extract figures (embedded images) from a Word document
#'
#' Finds each top-level body paragraph that contains an inline or
#' floating drawing (`w:drawing`), reads the relationship ID of the
#' referenced image (`a:blip r:embed`), and resolves it to the
#' corresponding media file via `word/_rels/document.xml.rels`. The
#' caption is read from the next sibling paragraph when it is styled
#' `Caption` (Word's default caption style, resolved the same way as
#' heading styles, via `style_id_for_name()`), matching the common
#' convention of placing a figure's caption immediately below it.
#'
#' @param document An `xml2::xml_document` for `word/document.xml`.
#' @param docx_path Path to the original .docx file, needed to read the
#'   relationships part and to later copy the referenced media file out
#'   of the archive.
#' @param caption_style_id The `w:styleId` that resolves to Word's
#'   `Caption` style (see `.docx_style_id_for_name()`), or `NA` if the
#'   style is absent.
#' @return A list of figures, each `list(rel_id, media_path, caption)`,
#'   where `media_path` is the path inside the .docx archive (e.g.
#'   `"word/media/image1.png"`) and `caption` is the caption text or
#'   `NA_character_`.
#' @keywords internal
.docx_extract_figures <- function(document, docx_path, caption_style_id = NA_character_) {
  body_paragraphs <- xml2::xml_find_all(document, ".//w:body/w:p")
  rels <- NULL

  figures <- list()
  for (i in seq_along(body_paragraphs)) {
    p <- body_paragraphs[[i]]
    blip_nodes <- xml2::xml_find_all(p, ".//*[local-name()='blip']")
    rel_ids <- unique(vapply(blip_nodes, .docx_blip_embed_id, character(1)))
    rel_ids <- rel_ids[!is.na(rel_ids)]
    if (length(rel_ids) == 0) next

    if (is.null(rels)) rels <- .docx_read_relationships(docx_path)
    caption <- if (i < length(body_paragraphs)) {
      .docx_paragraph_caption(body_paragraphs[[i + 1L]], caption_style_id)
    } else {
      NA_character_
    }

    for (id in rel_ids) {
      target <- rels[[id]]
      figures[[length(figures) + 1L]] <- list(
        rel_id = id,
        media_path = if (is.null(target)) NA_character_ else paste0("word/", target),
        caption = caption
      )
    }
  }

  figures
}

#' Read a `w:blip` node's `r:embed` relationship ID
#'
#' Queried one node at a time via `xml_find_first()` rather than batched
#' through `xml_find_chr()` on a nodeset: an attribute-wildcard XPath
#' (`./@*[local-name()=...]`) returns a result xml2 cannot always
#' coerce to a plain character vector when evaluated per-node inside a
#' larger nodeset, so this avoids that path entirely.
#'
#' @param blip_node A `blip` xml2 node (any namespace).
#' @keywords internal
.docx_blip_embed_id <- function(blip_node) {
  attr_node <- xml2::xml_find_first(blip_node, "./@*[local-name()='embed']")
  if (inherits(attr_node, "xml_missing")) NA_character_ else xml2::xml_text(attr_node)
}

#' Read a paragraph's text if it is styled as a caption
#' @param p A `w:p` xml2 node.
#' @param caption_style_id The `w:styleId` for the `Caption` style, or `NA`.
#' @keywords internal
.docx_paragraph_caption <- function(p, caption_style_id) {
  if (is.na(caption_style_id)) return(NA_character_)
  style_node <- xml2::xml_find_first(p, ".//w:pStyle")
  if (inherits(style_node, "xml_missing")) return(NA_character_)
  if (!identical(xml2::xml_attr(style_node, "val"), caption_style_id)) {
    return(NA_character_)
  }
  text <- trimws(.docx_text_accept_changes(p))
  if (!nzchar(text)) NA_character_ else text
}

#' Read word/_rels/document.xml.rels into a named list of id -> target
#' @param docx_path Path to the .docx file.
#' @keywords internal
.docx_read_relationships <- function(docx_path) {
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(docx_path, files = "word/_rels/document.xml.rels", exdir = tmp)

  rels_path <- file.path(tmp, "word/_rels/document.xml.rels")
  if (!file.exists(rels_path)) return(list())

  rels_xml <- xml2::read_xml(rels_path)
  rel_nodes <- xml2::xml_find_all(rels_xml, "//*[local-name()='Relationship']")

  out <- list()
  for (node in rel_nodes) {
    out[[xml2::xml_attr(node, "Id")]] <- xml2::xml_attr(node, "Target")
  }
  out
}
