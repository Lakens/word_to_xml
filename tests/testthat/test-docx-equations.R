.mns <- 'xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math"'

test_that(".omml_to_mathml converts a fraction to mfrac", {
  omath <- xml2::read_xml(paste0(
    '<m:oMath ', .mns, '>',
    "<m:f><m:num><m:r><m:t>1</m:t></m:r></m:num>",
    "<m:den><m:r><m:t>2</m:t></m:r></m:den></m:f>",
    "</m:oMath>"
  ))

  mathml <- .omml_to_mathml(omath, "inline")

  expect_equal(xml2::xml_name(xml2::xml_find_first(mathml, ".//mfrac")), "mfrac")
  expect_equal(xml2::xml_text(xml2::xml_find_first(mathml, ".//mfrac/mrow[1]")), "1")
  expect_equal(xml2::xml_text(xml2::xml_find_first(mathml, ".//mfrac/mrow[2]")), "2")
})

test_that(".omml_to_mathml converts a superscript to msup", {
  omath <- xml2::read_xml(paste0(
    '<m:oMath ', .mns, '>',
    "<m:sSup><m:e><m:r><m:t>x</m:t></m:r></m:e>",
    "<m:sup><m:r><m:t>2</m:t></m:r></m:sup></m:sSup>",
    "</m:oMath>"
  ))

  mathml <- .omml_to_mathml(omath, "block")

  msup <- xml2::xml_find_first(mathml, ".//msup")
  expect_false(inherits(msup, "xml_missing"))
  root <- xml2::xml_find_first(mathml, "/*")
  expect_equal(xml2::xml_name(root), "math")
  expect_equal(xml2::xml_attr(root, "display"), "block")
})

test_that(".omml_to_mathml renders a hidden-degree radical as msqrt", {
  omath <- xml2::read_xml(paste0(
    '<m:oMath ', .mns, '>',
    '<m:rad><m:radPr><m:degHide m:val="1"/></m:radPr>',
    "<m:deg/><m:e><m:r><m:t>x</m:t></m:r></m:e></m:rad>",
    "</m:oMath>"
  ))

  mathml <- .omml_to_mathml(omath, "inline")

  expect_false(inherits(xml2::xml_find_first(mathml, ".//msqrt"), "xml_missing"))
})

test_that(".omml_to_mathml renders a visible-degree radical as mroot", {
  omath <- xml2::read_xml(paste0(
    '<m:oMath ', .mns, '>',
    "<m:rad><m:radPr/>",
    "<m:deg><m:r><m:t>3</m:t></m:r></m:deg>",
    "<m:e><m:r><m:t>x</m:t></m:r></m:e></m:rad>",
    "</m:oMath>"
  ))

  mathml <- .omml_to_mathml(omath, "inline")

  expect_false(inherits(xml2::xml_find_first(mathml, ".//mroot"), "xml_missing"))
})

test_that(".omml_to_mathml renders a sum (nary) with sub and sup as msubsup", {
  omath <- xml2::read_xml(paste0(
    '<m:oMath ', .mns, '>',
    '<m:nary><m:naryPr><m:chr m:val="\u2211"/></m:naryPr>',
    "<m:sub><m:r><m:t>i</m:t></m:r></m:sub>",
    "<m:sup><m:r><m:t>n</m:t></m:r></m:sup>",
    "<m:e><m:r><m:t>x</m:t></m:r></m:e></m:nary>",
    "</m:oMath>"
  ))

  mathml <- .omml_to_mathml(omath, "block")

  op <- xml2::xml_find_first(mathml, ".//msubsup/mo")
  expect_equal(xml2::xml_text(op), "\u2211")
})

test_that(".omml_to_mathml defaults an nary operator to the integral sign", {
  omath <- xml2::read_xml(paste0(
    '<m:oMath ', .mns, '>',
    "<m:nary><m:naryPr/><m:e><m:r><m:t>x</m:t></m:r></m:e></m:nary>",
    "</m:oMath>"
  ))

  mathml <- .omml_to_mathml(omath, "inline")

  op <- xml2::xml_find_first(mathml, ".//mo")
  expect_equal(xml2::xml_text(op), "\u222b")
})

test_that(".omml_add_run classifies digits, letters, and symbols into mn/mi/mo", {
  omath <- xml2::read_xml(paste0('<m:oMath ', .mns, '><m:r><m:t>x=2</m:t></m:r></m:oMath>'))

  mathml <- .omml_to_mathml(omath, "inline")
  tokens <- xml2::xml_find_all(mathml, "./*")

  expect_equal(xml2::xml_name(tokens), c("mi", "mo", "mn"))
  expect_equal(xml2::xml_text(tokens), c("x", "=", "2"))
})

test_that(".docx_extract_equations distinguishes display (oMathPara) from inline oMath", {
  wns <- 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
  document_xml <- xml2::read_xml(paste0(
    '<w:document ', wns, ' ', .mns, '><w:body><w:p>',
    "<m:oMathPara><m:oMath><m:r><m:t>x</m:t></m:r></m:oMath></m:oMathPara>",
    "<m:oMath><m:r><m:t>y</m:t></m:r></m:oMath>",
    "</w:p></w:body></w:document>"
  ))

  equations <- .docx_extract_equations(document_xml)

  expect_length(equations, 2)
  expect_equal(equations[[1]]$display, "block")
  expect_equal(equations[[2]]$display, "inline")
})
