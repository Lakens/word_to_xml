#' Default-if-NULL operator
#' @keywords internal
#' @name grapes-or-or-grapes
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Extract the first balanced `{...}` JSON object from a string
#'
#' Citation managers place a JSON object directly after a field
#' instruction keyword, sometimes followed by other text (a trailing
#' random token, or `CSL_BIBLIOGRAPHY`). This finds the first
#' brace-balanced object so that trailing text doesn't break parsing.
#'
#' @param text Character string beginning at or before the opening brace.
#' @return The substring from the first `{` to its matching `}`, or
#'   `NULL` if no balanced object is found.
#' @keywords internal
.json_extract_first_object <- function(text) {
  start <- regexpr("\\{", text)
  if (start == -1) return(NULL)

  chars <- strsplit(text, "")[[1]]
  depth <- 0
  in_string <- FALSE
  escaped <- FALSE
  end <- NA_integer_

  for (i in seq.int(start, length(chars))) {
    ch <- chars[i]

    if (in_string) {
      if (escaped) {
        escaped <- FALSE
      } else if (ch == "\\") {
        escaped <- TRUE
      } else if (ch == '"') {
        in_string <- FALSE
      }
      next
    }

    if (ch == '"') {
      in_string <- TRUE
    } else if (ch == "{") {
      depth <- depth + 1
    } else if (ch == "}") {
      depth <- depth - 1
      if (depth == 0) {
        end <- i
        break
      }
    }
  }

  if (is.na(end)) return(NULL)
  substr(text, start, end)
}

#' Split a page range string into first/last page
#'
#' Used for both the EndNote `<pages>` field and the CSL-JSON `page`
#' field. A range may be separated by a hyphen, en dash, or em dash
#' (e.g. "123-145"), or be a single page number (e.g. "123"), in which
#' case `lpage` is `NA`.
#'
#' @param pages Character string, or `NA`.
#' @return A list with `fpage` and `lpage`, each a character scalar or
#'   `NA_character_`.
#' @keywords internal
.pages_split <- function(pages) {
  if (is.na(pages) || !nzchar(pages)) {
    return(list(fpage = NA_character_, lpage = NA_character_))
  }
  parts <- trimws(strsplit(pages, "[\u2013\u2014-]")[[1]])
  list(
    fpage = parts[1],
    lpage = if (length(parts) > 1) parts[2] else NA_character_
  )
}
