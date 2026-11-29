#' Build a map from paragraph style ID to heading level
#'
#' A paragraph's `w:pStyle` holds a style *ID* (`w:styleId`), which Word
#' assigns per template and can be localised (for example, the French
#' Normal.dotm template uses `Titre1` for what is still internally named
#' "heading 1"). The style's heading level is only recoverable from its
#' `w:name`, which Word keeps in English regardless of locale or
#' template, so this reads `word/styles.xml` to resolve style ID to
#' heading level rather than pattern-matching the style ID itself.
#'
#' @param styles An `xml2::xml_document` for `word/styles.xml`, or
#'   `NULL` if the part is absent.
#' @return A named integer vector, style ID -> heading level (1-9).
#' @keywords internal
.docx_heading_style_levels <- function(styles) {
  if (is.null(styles)) return(c())

  style_nodes <- xml2::xml_find_all(styles, ".//w:style[@w:type='paragraph']")

  levels <- c()
  for (s in style_nodes) {
    style_id <- xml2::xml_attr(s, "styleId")
    name_node <- xml2::xml_find_first(s, "./w:name")
    if (inherits(name_node, "xml_missing")) next
    name_val <- xml2::xml_attr(name_node, "val")
    m <- regmatches(name_val, regexpr("^heading ([0-9]+)$", name_val, ignore.case = TRUE))
    if (length(m) == 0 || nchar(m) == 0) next
    level <- as.integer(sub("^heading ", "", m, ignore.case = TRUE))
    levels[style_id] <- level
  }
  levels
}

#' Resolve a style's English name to its style ID
#'
#' The same locale/template problem `.docx_heading_style_levels()` solves
#' for headings applies to any named style (for example, Word's built-in
#' `Caption` style). This looks up `word/styles.xml` by `w:name` rather
#' than assuming the style ID matches the English name.
#'
#' @param styles An `xml2::xml_document` for `word/styles.xml`, or
#'   `NULL` if the part is absent.
#' @param name The style's English name, matched case-insensitively
#'   (for example `"Caption"`).
#' @return The style ID as a character scalar, or `NA_character_` if no
#'   style with that name is defined.
#' @keywords internal
.docx_style_id_for_name <- function(styles, name) {
  if (is.null(styles)) return(NA_character_)

  name_nodes <- xml2::xml_find_all(styles, ".//w:style/w:name")
  for (n in name_nodes) {
    if (identical(tolower(xml2::xml_attr(n, "val")), tolower(name))) {
      return(xml2::xml_attr(xml2::xml_parent(n), "styleId"))
    }
  }
  NA_character_
}

#' Does this paragraph contain a rendered-bibliography field's begin marker?
#'
#' Zotero (`ADDIN ZOTERO_BIBL ... CSL_BIBLIOGRAPHY`), Mendeley
#' (`ADDIN Mendeley Bibliography ... CSL_BIBLIOGRAPHY`), EndNote
#' (`ADDIN EN.REFLIST`), and Word's native feature (`BIBLIOGRAPHY`)
#' each render their bibliography starting from a single field in the
#' first reference's paragraph; every later reference is its own plain
#' paragraph with no field markers at all (confirmed against real
#' Zotero- and Mendeley-generated documents: the field's `begin`/
#' `instrText`/`separate` markers sit entirely inside the first
#' paragraph, and the rest of the reference list simply follows as
#' ordinary paragraphs to the end of the section). So a bibliography is
#' recognised by this one marker paragraph, not by matching every
#' paragraph that follows it.
#'
#' @param p A `w:p` xml2 node.
#' @return `TRUE` if this paragraph contains a bibliography field.
#' @keywords internal
.docx_paragraph_starts_bibliography <- function(p) {
  instr_nodes <- xml2::xml_find_all(p, ".//w:instrText")
  if (length(instr_nodes) == 0) return(FALSE)
  instr <- paste0(vapply(instr_nodes, xml2::xml_text, character(1)), collapse = "")
  grepl("ADDIN\\s+ZOTERO_BIBL", instr) ||
    grepl("ADDIN\\s+(Mendeley\\s+)?Bibliography", instr, ignore.case = TRUE) ||
    grepl("ADDIN\\s+EN\\.REFLIST", instr) ||
    grepl("^\\s*BIBLIOGRAPHY\\b", instr)
}

#' Split document body paragraphs into sections by heading style
#'
#' A paragraph is treated as a heading when its style resolves (via
#' `.docx_heading_style_levels()`) to one of Word's built-in heading
#' levels. The heading level comes from that resolved level, not from
#' the raw style ID.
#'
#' Once a paragraph starts a rendered bibliography (see
#' `.docx_paragraph_starts_bibliography()`), that paragraph and every
#' later paragraph in the same section are excluded from the section's
#' `paragraphs`: this is the same reference-list content
#' `.refs_extract_all()` already reads from the citation-manager field
#' codes into structured `<ref-list>` entries, so keeping it here too
#' would duplicate the reference list as flattened body prose.
#'
#' @param document An `xml2::xml_document` for `word/document.xml`.
#' @param styles An `xml2::xml_document` for `word/styles.xml`, or
#'   `NULL`. When `NULL`, no paragraph is recognised as a heading and
#'   the whole body becomes a single untitled section.
#' @return A list of sections, each `list(level, title, paragraphs)`
#'   where `paragraphs` is a character vector of the section's body
#'   text, one entry per `w:p` that is not itself a heading or part of
#'   a rendered bibliography.
#' @keywords internal
.docx_split_sections <- function(document, styles = NULL) {
  body_paragraphs <- xml2::xml_find_all(document, ".//w:body/w:p")
  heading_levels <- .docx_heading_style_levels(styles)

  sections <- list()
  current <- list(level = 0L, title = NA_character_, paragraphs = character(0))
  in_bibliography <- FALSE

  heading_level <- function(p) {
    style_node <- xml2::xml_find_first(p, ".//w:pStyle")
    if (inherits(style_node, "xml_missing")) return(NA_integer_)
    style_id <- xml2::xml_attr(style_node, "val")
    level <- heading_levels[style_id]
    if (is.null(level) || length(level) == 0 || is.na(level)) NA_integer_ else level
  }

  for (p in body_paragraphs) {
    level <- heading_level(p)

    if (!is.na(level)) {
      if (length(current$paragraphs) > 0 || !is.na(current$title)) {
        sections[[length(sections) + 1]] <- current
      }
      current <- list(level = level, title = .docx_text_accept_changes(p), paragraphs = character(0))
      in_bibliography <- FALSE
      next
    }

    if (!in_bibliography && .docx_paragraph_starts_bibliography(p)) {
      in_bibliography <- TRUE
    }
    if (in_bibliography) next

    text <- .docx_text_accept_changes(p)
    if (nzchar(trimws(text))) {
      current$paragraphs <- c(current$paragraphs, text)
    }
  }

  if (length(current$paragraphs) > 0 || !is.na(current$title)) {
    sections[[length(sections) + 1]] <- current
  }

  sections
}
