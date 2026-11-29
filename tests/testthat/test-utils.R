test_that(".json_extract_first_object finds a balanced object with trailing text", {
  text <- ' {"a":1,"b":{"c":2}} RND12345'
  expect_equal(.json_extract_first_object(text), '{"a":1,"b":{"c":2}}')
})

test_that(".json_extract_first_object handles braces inside strings", {
  text <- ' {"a":"text with } inside"} trailing'
  expect_equal(.json_extract_first_object(text), '{"a":"text with } inside"}')
})

test_that(".json_extract_first_object returns NULL when there is no object", {
  expect_null(.json_extract_first_object("no braces here"))
})

test_that("%||% returns the right-hand side only when the left is NULL", {
  expect_equal(NULL %||% "default", "default")
  expect_equal("value" %||% "default", "value")
  expect_true(is.na(NA_character_ %||% "default"))
})
