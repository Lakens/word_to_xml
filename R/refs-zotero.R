#' Parse a Zotero citation field
#'
#' Zotero inline citations use an instruction beginning with
#' `ADDIN ZOTERO_ITEM CSL_CITATION`, directly followed (no separating
#' space) by a CSL-JSON object. The bibliography uses
#' `ADDIN ZOTERO_BIBL ... CSL_BIBLIOGRAPHY`, which may or may not itself
#' carry a JSON object between the two markers.
#'
#' @param instr Concatenated field instruction text, as returned by
#'   `.docx_find_fields()`.
#' @return A parsed CSL-JSON list (from `jsonlite::fromJSON`), or `NULL`
#'   if `instr` is not a Zotero citation field.
#' @keywords internal
.zotero_parse_citation <- function(instr) {
  if (!grepl("ADDIN\\s+ZOTERO_ITEM\\s+CSL_CITATION", instr)) {
    return(NULL)
  }
  json_text <- sub(".*ADDIN\\s+ZOTERO_ITEM\\s+CSL_CITATION", "", instr)
  json_text <- .json_extract_first_object(json_text)
  if (is.null(json_text)) return(NULL)
  jsonlite::fromJSON(json_text, simplifyVector = FALSE)
}

#' Is this field instruction a Zotero bibliography field?
#' @param instr Field instruction text.
#' @keywords internal
.zotero_is_bibl <- function(instr) {
  grepl("ADDIN\\s+ZOTERO_BIBL", instr)
}

#' Convert one Zotero CSL-JSON citationItem to a JATS element-citation
#'
#' @param item_data The `itemData` element of one `citationItems` entry
#'   (already parsed from JSON).
#' @return A list describing the reference, in the shape expected by
#'   `.jats_build_ref_list()`: `authors` (list of `given`/`family`),
#'   `title`, `source`, `year`, `volume`, `issue`, `fpage`, `lpage`,
#'   `doi`, `publication_type`.
#' @keywords internal
.zotero_csl_to_ref <- function(item_data) {
  authors <- lapply(item_data[["author"]], function(a) {
    list(
      family = a[["family"]] %||% NA_character_,
      given = a[["given"]] %||% NA_character_,
      literal = a[["literal"]] %||% NA_character_
    )
  })

  year <- NA_character_
  date_parts <- item_data[["issued"]][["date-parts"]]
  if (!is.null(date_parts) && length(date_parts) > 0 && length(date_parts[[1]]) > 0) {
    year <- as.character(date_parts[[1]][[1]])
  }

  pages <- .pages_split(item_data[["page"]] %||% NA_character_)

  list(
    authors = authors,
    title = item_data[["title"]] %||% NA_character_,
    source = item_data[["container-title"]] %||% item_data[["publisher"]] %||% NA_character_,
    year = year,
    volume = item_data[["volume"]] %||% NA_character_,
    issue = item_data[["issue"]] %||% NA_character_,
    fpage = pages$fpage,
    lpage = pages$lpage,
    doi = item_data[["DOI"]] %||% NA_character_,
    publication_type = item_data[["type"]] %||% NA_character_,
    url = item_data[["URL"]] %||% NA_character_
  )
}
