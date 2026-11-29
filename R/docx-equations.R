#' Convert OOXML Math (OMML) to MathML
#'
#' This is an independent implementation of the public, documented
#' structural correspondence between OOXML Math (the
#' `http://schemas.openxmlformats.org/officeDocument/2006/math`
#' namespace) and W3C MathML: it covers the common manuscript cases
#' (text runs, fractions, subscripts/superscripts, radicals, and n-ary
#' operators such as sums/integrals/products), not the full OMML
#' surface (matrices, bars, boxed/phantom formatting, and the math
#' alphanumeric Unicode plane for styled variables are not handled; a
#' construct this does not recognise is passed through as its own
#' plain text rather than dropped silently).
#'
#' @param omath_node An `xml2` node for `m:oMath` (and its children).
#' @return A MathML `xml2::xml_document` with `<math>` as the root.
#' @keywords internal
.omml_to_mathml <- function(omath_node, display = c("inline", "block")) {
  display <- match.arg(display)
  math_doc <- xml2::xml_new_root(
    "math", xmlns = "http://www.w3.org/1998/Math/MathML", display = display
  )
  for (child in xml2::xml_children(omath_node)) {
    .omml_convert_node(child, math_doc)
  }
  math_doc
}

#' Dispatch one OMML node to the matching MathML builder
#' @param node An OMML xml2 node.
#' @param parent The MathML xml2 node to attach the result to.
#' @keywords internal
.omml_convert_node <- function(node, parent) {
  name <- xml2::xml_name(node)
  switch(name,
    r = .omml_add_run(node, parent),
    f = .omml_add_fraction(node, parent),
    sSub = .omml_add_script(node, parent, "msub", c("e", "sub")),
    sSup = .omml_add_script(node, parent, "msup", c("e", "sup")),
    sSubSup = .omml_add_script(node, parent, "msubsup", c("e", "sub", "sup")),
    rad = .omml_add_radical(node, parent),
    nary = .omml_add_nary(node, parent),
    d = .omml_add_delimiter(node, parent),
    e = .omml_convert_children(node, parent),
    num = .omml_convert_children(node, parent),
    den = .omml_convert_children(node, parent),
    .omml_convert_children(node, parent)
  )
}

#' @keywords internal
.omml_convert_children <- function(node, parent) {
  for (child in xml2::xml_children(node)) {
    .omml_convert_node(child, parent)
  }
}

#' Convert a text run (`m:r`/`m:t`) to `mi`/`mn`/`mo` tokens
#'
#' Each character is classified independently (digits become `<mn>`,
#' ASCII letters become `<mi>`, everything else becomes `<mo>`), the
#' same per-character approach OMML itself uses, rather than treating
#' the whole run as one token. Consecutive characters of the same kind
#' are grouped into a single element.
#' @keywords internal
.omml_add_run <- function(r_node, parent) {
  text <- paste0(xml2::xml_text(xml2::xml_find_all(r_node, ".//m:t")), collapse = "")
  if (!nzchar(text)) return(invisible(NULL))

  chars <- strsplit(text, "")[[1]]
  kind_of <- function(ch) {
    if (grepl("^[0-9]$", ch)) "mn" else if (grepl("^[A-Za-z]$", ch)) "mi" else "mo"
  }
  kinds <- vapply(chars, kind_of, character(1))

  run_starts <- c(1L, which(kinds[-1] != kinds[-length(kinds)]) + 1L)
  for (i in seq_along(run_starts)) {
    start <- run_starts[i]
    end <- if (i < length(run_starts)) run_starts[i + 1L] - 1L else length(chars)
    xml2::xml_add_child(parent, kinds[start], paste0(chars[start:end], collapse = ""))
  }
}

#' @keywords internal
.omml_add_fraction <- function(f_node, parent) {
  mfrac <- xml2::xml_add_child(parent, "mfrac")
  num <- xml2::xml_find_first(f_node, "./m:num")
  den <- xml2::xml_find_first(f_node, "./m:den")
  .omml_add_mrow_for(num, mfrac)
  .omml_add_mrow_for(den, mfrac)
}

#' Add `msub`/`msup`/`msubsup`, each child wrapped in its own `mrow`
#' @param tags Child element names to read from `node`, in the order
#'   MathML expects them (base first, then subscript/superscript).
#' @keywords internal
.omml_add_script <- function(node, parent, mathml_tag, tags) {
  wrapper <- xml2::xml_add_child(parent, mathml_tag)
  for (tag in tags) {
    child <- xml2::xml_find_first(node, paste0("./m:", tag))
    .omml_add_mrow_for(child, wrapper)
  }
}

#' @keywords internal
.omml_add_mrow_for <- function(node, parent) {
  mrow <- xml2::xml_add_child(parent, "mrow")
  if (!inherits(node, "xml_missing") && !is.null(node)) {
    .omml_convert_children(node, mrow)
  }
}

#' A radical is `<msqrt>` when its degree is hidden, `<mroot>` otherwise
#' @keywords internal
.omml_add_radical <- function(rad_node, parent) {
  deg_hide_node <- xml2::xml_find_first(rad_node, "./m:radPr/m:degHide")
  deg_hidden <- !inherits(deg_hide_node, "xml_missing") &&
    !identical(xml2::xml_attr(deg_hide_node, "val"), "0") &&
    !identical(xml2::xml_attr(deg_hide_node, "val"), "false")

  base_node <- xml2::xml_find_first(rad_node, "./m:e")
  if (deg_hidden) {
    sqrt_node <- xml2::xml_add_child(parent, "msqrt")
    .omml_convert_children(base_node, sqrt_node)
  } else {
    root_node <- xml2::xml_add_child(parent, "mroot")
    .omml_add_mrow_for(base_node, root_node)
    .omml_add_mrow_for(xml2::xml_find_first(rad_node, "./m:deg"), root_node)
  }
}

#' An n-ary operator (sum/integral/product): defaults to the integral
#' sign when no explicit character is given, and places sub/sup as
#' `msubsup`/`msub`/`msup` when both are shown, matching the common
#' subsup limit placement (the under/over placement for a displayed
#' sum is not distinguished here).
#' @keywords internal
.omml_add_nary <- function(nary_node, parent) {
  chr_node <- xml2::xml_find_first(nary_node, "./m:naryPr/m:chr")
  op_char <- if (inherits(chr_node, "xml_missing")) {
    intToUtf8(0x222b) # integral sign, OMML's default n-ary operator
  } else {
    xml2::xml_attr(chr_node, "val")
  }

  sub_node <- xml2::xml_find_first(nary_node, "./m:sub")
  sup_node <- xml2::xml_find_first(nary_node, "./m:sup")
  has_sub <- !inherits(sub_node, "xml_missing")
  has_sup <- !inherits(sup_node, "xml_missing")

  mrow <- xml2::xml_add_child(parent, "mrow")
  if (has_sub && has_sup) {
    wrapper <- xml2::xml_add_child(mrow, "msubsup")
    xml2::xml_add_child(wrapper, "mo", op_char)
    .omml_add_mrow_for(sub_node, wrapper)
    .omml_add_mrow_for(sup_node, wrapper)
  } else if (has_sub) {
    wrapper <- xml2::xml_add_child(mrow, "msub")
    xml2::xml_add_child(wrapper, "mo", op_char)
    .omml_add_mrow_for(sub_node, wrapper)
  } else if (has_sup) {
    wrapper <- xml2::xml_add_child(mrow, "msup")
    xml2::xml_add_child(wrapper, "mo", op_char)
    .omml_add_mrow_for(sup_node, wrapper)
  } else {
    xml2::xml_add_child(mrow, "mo", op_char)
  }
  .omml_convert_children(xml2::xml_find_first(nary_node, "./m:e"), mrow)
}

#' A delimiter (`m:d`, parentheses/brackets around an expression)
#' @keywords internal
.omml_add_delimiter <- function(d_node, parent) {
  beg_node <- xml2::xml_find_first(d_node, "./m:dPr/m:begChr")
  end_node <- xml2::xml_find_first(d_node, "./m:dPr/m:endChr")
  beg_char <- if (inherits(beg_node, "xml_missing")) "(" else xml2::xml_attr(beg_node, "val")
  end_char <- if (inherits(end_node, "xml_missing")) ")" else xml2::xml_attr(end_node, "val")
  if (!nzchar(beg_char)) beg_char <- "("
  if (!nzchar(end_char)) end_char <- ")"

  mrow <- xml2::xml_add_child(parent, "mrow")
  xml2::xml_add_child(mrow, "mo", beg_char)
  for (e_node in xml2::xml_find_all(d_node, "./m:e")) {
    .omml_add_mrow_for(e_node, mrow)
  }
  xml2::xml_add_child(mrow, "mo", end_char)
}

#' Find all equations in a Word document
#'
#' @param document An `xml2::xml_document` for `word/document.xml`.
#' @return A list of `list(mathml, display)` where `mathml` is the
#'   MathML string and `display` is `"inline"` or `"block"`
#'   (`m:oMathPara` marks a display equation; a bare `m:oMath` is
#'   inline).
#' @keywords internal
.docx_extract_equations <- function(document) {
  equations <- list()

  for (para in xml2::xml_find_all(document, ".//m:oMathPara")) {
    for (omath in xml2::xml_find_all(para, "./m:oMath")) {
      mathml <- .omml_to_mathml(omath, "block")
      equations[[length(equations) + 1L]] <- list(
        mathml = as.character(mathml), display = "block"
      )
    }
  }

  for (omath in xml2::xml_find_all(document, ".//m:oMath[not(ancestor::m:oMathPara)]")) {
    mathml <- .omml_to_mathml(omath, "inline")
    equations[[length(equations) + 1L]] <- list(
      mathml = as.character(mathml), display = "inline"
    )
  }

  equations
}
