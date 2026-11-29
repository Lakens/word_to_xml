#' Read the internal XML parts of a .docx file
#'
#' A .docx file is a zip archive. This reads the parts needed for
#' conversion: the main document body, numbering/style definitions used
#' to recognise headings, footnotes/endnotes, core/app document
#' properties, and any custom XML parts (used by Word's native
#' bibliography feature, and by some citation managers, to store
#' structured data outside `document.xml`).
#'
#' @param path Path to a .docx file.
#' @return A list with `document`, `styles`, `numbering`, `footnotes`,
#'   `endnotes`, `core_props`, `app_props`, and `custom_xml` (a named
#'   list, possibly empty), each an `xml2::xml_document` or `NULL` if
#'   the part is absent.
#' @keywords internal
.docx_read_parts <- function(path) {
  if (!file.exists(path)) {
    stop("File not found: ", path)
  }

  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = tmp)

  read_part <- function(rel_path) {
    full <- file.path(tmp, rel_path)
    if (!file.exists(full)) return(NULL)
    xml2::read_xml(full)
  }

  custom_xml_dir <- file.path(tmp, "customXml")
  custom_xml <- list()
  if (dir.exists(custom_xml_dir)) {
    item_files <- list.files(custom_xml_dir, pattern = "^item[0-9]+\\.xml$", full.names = TRUE)
    for (f in item_files) {
      custom_xml[[basename(f)]] <- xml2::read_xml(f)
    }
  }

  list(
    document = read_part("word/document.xml"),
    styles = read_part("word/styles.xml"),
    numbering = read_part("word/numbering.xml"),
    footnotes = read_part("word/footnotes.xml"),
    endnotes = read_part("word/endnotes.xml"),
    core_props = read_part("docProps/core.xml"),
    app_props = read_part("docProps/app.xml"),
    custom_xml = custom_xml
  )
}
