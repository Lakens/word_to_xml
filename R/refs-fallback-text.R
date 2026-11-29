#' Parse a reference list from rendered bibliography text
#'
#' Used when no recognised citation-manager field codes are found (a
#' manually typed reference list, or a document flattened to plain text
#' before reference fields could be extracted). This applies heuristics
#' to common reference formats and is lower-confidence than field-code
#' extraction: results should be flagged as such in the JATS output.
#'
#' @param lines Character vector, one rendered reference entry per
#'   element (already split from the bibliography section).
#' @return A list of reference lists, same shape as
#'   `.zotero_csl_to_ref()`, each with an added `low_confidence = TRUE`
#'   and the original `raw_text` preserved.
#' @keywords internal
.fallback_parse_reference_list <- function(lines) {
  lapply(lines, .fallback_parse_one_reference)
}

#' Parse a single rendered reference line
#'
#' Recognises a common author-date pattern:
#' `Family, G. (Year). Title. Source, Volume(Issue), fpage-lpage.`
#' Falls back to keeping only the raw text when the pattern doesn't
#' match, rather than guessing at fields it can't support.
#'
#' @param line A single reference entry, as rendered text.
#' @keywords internal
.fallback_parse_one_reference <- function(line) {
  line <- trimws(line)
  doi <- .fallback_extract_doi(line)

  m <- regmatches_first(
    line,
    paste0(
      "^(?<authors>.+?)\\((?<year>\\d{4}[a-z]?)\\)\\.\\s*",
      "(?<title>.+?)\\.\\s*",
      "(?<source>[^,]+)",
      "(?:,\\s*(?<volume>\\d+)(?:\\((?<issue>[^)]+)\\))?)?",
      "(?:,\\s*(?<fpage>\\d+)-(?<lpage>\\d+))?\\.?\\s*$"
    )
  )

  if (is.null(m)) {
    return(list(
      authors = list(),
      title = NA_character_,
      source = NA_character_,
      year = NA_character_,
      volume = NA_character_,
      issue = NA_character_,
      fpage = NA_character_,
      lpage = NA_character_,
      doi = doi,
      url = NA_character_,
      publication_type = NA_character_,
      low_confidence = TRUE,
      raw_text = line
    ))
  }

  list(
    authors = .fallback_split_authors(m[["authors"]]),
    title = trimws(m[["title"]]),
    source = trimws(m[["source"]]),
    year = m[["year"]],
    volume = m[["volume"]],
    issue = m[["issue"]],
    fpage = m[["fpage"]],
    lpage = m[["lpage"]],
    doi = doi,
    url = NA_character_,
    publication_type = NA_character_,
    low_confidence = TRUE,
    raw_text = line
  )
}

#' Extract a DOI from rendered reference text
#'
#' Many rendered bibliographies append the DOI as a bare identifier or
#' as an `https://doi.org/...` URL. This recognises either form.
#'
#' @param line A single reference entry, as rendered text.
#' @return The DOI string (without a URL prefix), or `NA_character_`.
#' @keywords internal
.fallback_extract_doi <- function(line) {
  m <- regmatches_first(
    line,
    "(?:https?://(?:dx\\.)?doi\\.org/|doi:\\s*)(?<doi>10\\.\\S+?)\\.?\\s*$"
  )
  if (is.null(m)) NA_character_ else sub("[.,;]+$", "", m[["doi"]])
}

#' Split a rendered author-list string into family/given parts
#'
#' Handles "Family, G. N., & Family2, A." style lists. This is a
#' heuristic over free text and will not handle every style correctly.
#'
#' @param text Rendered author-list text.
#' @keywords internal
.fallback_split_authors <- function(text) {
  text <- trimws(sub("\\s*,?\\s*$", "", text))
  parts <- strsplit(text, ",\\s*&\\s*|\\s*&\\s*|;\\s*")[[1]]
  lapply(parts, function(p) {
    bits <- strsplit(trimws(p), ",\\s*")[[1]]
    list(
      family = bits[1] %||% NA_character_,
      given = if (length(bits) > 1) bits[2] else NA_character_,
      literal = NA_character_
    )
  })
}

#' Match a Perl-compatible regex with named groups, return a named list
#' @param text Character string to match.
#' @param pattern PCRE pattern with `(?<name>...)` named groups.
#' @keywords internal
regmatches_first <- function(text, pattern) {
  m <- regexpr(pattern, text, perl = TRUE)
  if (m == -1) return(NULL)
  groups <- attr(m, "capture.names")
  starts <- attr(m, "capture.start")[1, ]
  lengths <- attr(m, "capture.length")[1, ]
  result <- list()
  for (i in seq_along(groups)) {
    if (!nzchar(groups[i])) next
    val <- if (lengths[i] <= 0) NA_character_ else {
      substr(text, starts[i], starts[i] + lengths[i] - 1)
    }
    result[[groups[i]]] <- val
  }
  result
}
