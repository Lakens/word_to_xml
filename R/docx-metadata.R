#' Extract document metadata from docProps/core.xml and app.xml
#'
#' `docProps/core.xml` holds the Dublin Core properties Word exposes
#' under File > Info (title, the last person to save the file, creation
#' and modification timestamps). None of this is a reliable source for
#' a paper's actual title or author list: `dc:creator`/`cp:lastModifiedBy`
#' name whoever last saved the file, not the manuscript's authors (see
#' `.docx_extract_authors()`, which reads the byline from body text
#' instead). This is kept only as a fallback title and as provenance
#' information.
#'
#' @param core_props An `xml2::xml_document` for `docProps/core.xml`, or
#'   `NULL` if the part is absent.
#' @param app_props An `xml2::xml_document` for `docProps/app.xml`, or
#'   `NULL` if the part is absent.
#' @return A list with `title`, `last_modified_by`, `created`,
#'   `modified` (all character, or `NA_character_`).
#' @keywords internal
.docx_extract_metadata <- function(core_props, app_props) {
  text1 <- function(doc, xpath) {
    if (is.null(doc)) return(NA_character_)
    node <- xml2::xml_find_first(doc, xpath)
    if (inherits(node, "xml_missing")) return(NA_character_)
    val <- xml2::xml_text(node)
    if (!nzchar(val)) NA_character_ else val
  }

  list(
    title = text1(core_props, ".//*[local-name()='title']"),
    last_modified_by = text1(core_props, ".//*[local-name()='lastModifiedBy']"),
    created = text1(core_props, ".//*[local-name()='created']"),
    modified = text1(core_props, ".//*[local-name()='modified']")
  )
}
