#' Build a JATS `<article>` document from extracted parts
#'
#' @param title Article title, or `NA`.
#' @param sections List of sections as returned by
#'   `.docx_split_sections()`.
#' @param tables List of tables as returned by `.docx_extract_tables()`.
#' @param figures List of figures as returned by
#'   `.docx_extract_figures()`.
#' @param notes List of footnotes/endnotes as returned by
#'   `.docx_extract_notes()`.
#' @param refs List of references as returned by `.refs_extract_all()`.
#' @param links List of hyperlinks as returned by
#'   `.docx_extract_hyperlinks()`. JATS has no single element for "all
#'   hyperlinks in the document" the way metacheck's `url` table does;
#'   these are recorded as a labelled list in `<back>` rather than
#'   inline, since inline paragraph markup is not preserved by
#'   `.docx_split_sections()` (paragraphs are flattened to plain text).
#' @param metadata List as returned by `.docx_extract_metadata()`,
#'   stored as provenance in `<custom-meta-group>` rather than as
#'   article metadata proper (see `word_to_jats()` for why).
#' @param equations List of equations as returned by
#'   `.docx_extract_equations()`. Like tables and figures, these are
#'   placed in the body in extraction order rather than inline at
#'   their original position in the text, for the same reason
#'   (paragraphs are flattened to plain text).
#' @return An `xml2::xml_document` for the assembled JATS article.
#' @keywords internal
.jats_build_article <- function(title, sections, tables, figures, notes, refs, metadata,
                                 links = list(), equations = list()) {
  doc <- xml2::xml_new_root(
    "article",
    "article-type" = "research-article",
    "dtd-version" = "1.4",
    "xml:lang" = "en",
    "xmlns:xlink" = "http://www.w3.org/1999/xlink"
  )

  front <- xml2::xml_add_child(doc, "front")
  article_meta <- xml2::xml_add_child(front, "article-meta")
  title_group <- xml2::xml_add_child(article_meta, "title-group")
  xml2::xml_add_child(title_group, "article-title", if (is.na(title)) "" else title)
  .jats_add_word_metadata(article_meta, metadata)

  body <- xml2::xml_add_child(doc, "body")
  .jats_add_sections(body, sections, tables, figures)
  .jats_add_equations(body, equations)

  back <- xml2::xml_add_child(doc, "back")
  .jats_add_footnotes(back, notes)
  .jats_add_ref_list(back, refs)
  .jats_add_links(back, links)

  doc
}

#' @keywords internal
.jats_add_links <- function(back, links) {
  if (length(links) == 0) return(invisible(NULL))

  sec <- xml2::xml_add_child(back, "sec", "sec-type" = "link-list")
  xml2::xml_add_child(sec, "title", "Hyperlinks")
  for (link in links) {
    xml2::xml_add_child(
      sec, "ext-link", link$link_text %||% link$href,
      "ext-link-type" = "uri", "xlink:href" = link$href
    )
  }
}

#' @keywords internal
.jats_add_word_metadata <- function(article_meta, metadata) {
  fields <- metadata[c("last_modified_by", "created", "modified")]
  fields <- fields[!vapply(fields, is.na, logical(1))]
  if (length(fields) == 0) return(invisible(NULL))

  group <- xml2::xml_add_child(article_meta, "custom-meta-group")
  names_map <- c(
    last_modified_by = "word-last-modified-by",
    created = "word-created",
    modified = "word-modified"
  )
  for (key in names(fields)) {
    meta <- xml2::xml_add_child(group, "custom-meta")
    xml2::xml_add_child(meta, "meta-name", names_map[[key]])
    xml2::xml_add_child(meta, "meta-value", fields[[key]])
  }
}

#' @keywords internal
.jats_add_footnotes <- function(back, notes) {
  if (length(notes) == 0) return(invisible(NULL))

  fn_group <- xml2::xml_add_child(back, "fn-group")
  for (n in notes) {
    fn <- xml2::xml_add_child(fn_group, "fn", id = paste0(n$type, "-", n$id))
    xml2::xml_add_child(fn, "p", n$text)
  }
}

#' @keywords internal
.jats_add_sections <- function(body, sections, tables, figures) {
  table_i <- 1L
  figure_i <- 1L

  for (s in sections) {
    sec <- xml2::xml_add_child(body, "sec")
    if (!is.na(s$title)) {
      xml2::xml_add_child(sec, "title", s$title)
    }
    for (para in s$paragraphs) {
      xml2::xml_add_child(sec, "p", para)
    }
  }

  for (tbl in tables) {
    table_wrap <- xml2::xml_add_child(body, "table-wrap", id = paste0("T", table_i))
    xml2::xml_add_child(table_wrap, "label", paste0("Table ", table_i))
    if (!is.null(tbl$caption) && !is.na(tbl$caption)) {
      caption_node <- xml2::xml_add_child(table_wrap, "caption")
      xml2::xml_add_child(caption_node, "p", tbl$caption)
    }
    table_node <- xml2::xml_add_child(table_wrap, "table")
    for (row in tbl$rows) {
      tr <- xml2::xml_add_child(table_node, "tr")
      for (cell in row) {
        xml2::xml_add_child(tr, "td", cell)
      }
    }
    table_i <- table_i + 1L
  }

  for (fig in figures) {
    fig_node <- xml2::xml_add_child(body, "fig", id = paste0("F", figure_i))
    xml2::xml_add_child(fig_node, "label", paste0("Figure ", figure_i))
    if (!is.null(fig$caption) && !is.na(fig$caption)) {
      caption_node <- xml2::xml_add_child(fig_node, "caption")
      xml2::xml_add_child(caption_node, "p", fig$caption)
    }
    xml2::xml_add_child(
      fig_node, "graphic",
      "xlink:href" = if (is.null(fig$media_path) || is.na(fig$media_path)) "" else fig$media_path
    )
    figure_i <- figure_i + 1L
  }
}

#' @keywords internal
.jats_add_equations <- function(body, equations) {
  for (i in seq_along(equations)) {
    eq <- equations[[i]]
    tag <- if (identical(eq$display, "block")) "disp-formula" else "inline-formula"
    formula <- xml2::xml_add_child(body, tag, id = paste0("E", i))
    xml2::xml_add_child(formula, xml2::read_xml(eq$mathml))
  }
}

#' @keywords internal
.jats_add_ref_list <- function(back, refs) {
  if (length(refs) == 0) return(invisible(NULL))

  ref_list <- xml2::xml_add_child(back, "ref-list")
  xml2::xml_add_child(ref_list, "title", "References")

  for (i in seq_along(refs)) {
    r <- refs[[i]]
    ref <- xml2::xml_add_child(ref_list, "ref", id = paste0("B", i))
    citation <- xml2::xml_add_child(
      ref, "element-citation",
      "publication-type" = r$publication_type %||% "journal"
    )

    if (length(r$authors) > 0) {
      person_group <- xml2::xml_add_child(
        citation, "person-group", "person-group-type" = "author"
      )
      for (a in r$authors) {
        name_node <- xml2::xml_add_child(person_group, "name")
        if (!is.null(a$family) && !is.na(a$family)) {
          xml2::xml_add_child(name_node, "surname", a$family)
        }
        if (!is.null(a$given) && !is.na(a$given)) {
          xml2::xml_add_child(name_node, "given-names", a$given)
        }
      }
    }

    if (!is.null(r$title) && !is.na(r$title)) {
      xml2::xml_add_child(citation, "article-title", r$title)
    }
    if (!is.null(r$source) && !is.na(r$source)) {
      xml2::xml_add_child(citation, "source", r$source)
    }
    if (!is.null(r$year) && !is.na(r$year)) {
      xml2::xml_add_child(citation, "year", r$year)
    }
    if (!is.null(r$volume) && !is.na(r$volume)) {
      xml2::xml_add_child(citation, "volume", r$volume)
    }
    if (!is.null(r$fpage) && !is.na(r$fpage)) {
      xml2::xml_add_child(citation, "fpage", r$fpage)
    }
    if (!is.null(r$lpage) && !is.na(r$lpage)) {
      xml2::xml_add_child(citation, "lpage", r$lpage)
    }
    if (!is.null(r$doi) && !is.na(r$doi)) {
      xml2::xml_add_child(
        citation, "pub-id", r$doi, "pub-id-type" = "doi"
      )
    }
    if (!is.null(r$url) && !is.na(r$url)) {
      xml2::xml_add_child(
        citation, "ext-link", r$url,
        "ext-link-type" = "uri", "xlink:href" = r$url
      )
    }
    if (isTRUE(r$low_confidence)) {
      xml2::xml_add_child(
        citation, "note", r$raw_text %||% "", "note-type" = "low-confidence-extraction"
      )
    }
  }
}
