# See the files in tests/testthat/targetrwe-dev-style: There is an input and an
# expected output version. Tests fail if the output of the style transformation
# is not equal to the expected output also see `help('styler:::test_collection',
# 'styler')`
#
# To add a new test:
# 1. Create a file ending in `-in.R` in tests/testthat/targetrwe-dev-style/
# 2. Run `devtools::test()` to automatically generate the corresponding `-out.R`
#    file
# 3. Add a `test_that` block below using `styler:::test_collection`

test_that("exclamation space reduction", {
  expect_warning(
    styler:::test_collection(
      "targetrwe-dev-style/",
      "excl-space-reduction",
      transformer = targetrwe_dev_style_text
    ),
    NA
  )
})

test_that("colon space reduction", {
  expect_warning(
    styler:::test_collection(
      "targetrwe-dev-style/",
      "colon-space-reduction",
      transformer = targetrwe_dev_style_text
    ),
    NA
  )
})

test_that("comma and or line break preservation", {
  expect_warning(
    styler:::test_collection(
      "targetrwe-dev-style/",
      "comma-and-or-line-break",
      transformer = targetrwe_dev_style_text
    ),
    NA
  )
})

test_that("curly brace line breaks", {
  expect_warning(
    styler:::test_collection(
      "targetrwe-dev-style/",
      "curly-brace-line-breaks",
      transformer = targetrwe_dev_style_text
    ),
    NA
  )
})

test_that("blank lines in braces", {
  expect_warning(
    styler:::test_collection(
      "targetrwe-dev-style/",
      "blank-lines-in-braces",
      transformer = targetrwe_dev_style_text
    ),
    NA
  )
})

test_that("blank lines in parentheses", {
  expect_warning(
    styler:::test_collection(
      "targetrwe-dev-style/",
      "blank-lines-in-parens",
      transformer = targetrwe_dev_style_text
    ),
    NA
  )
})

test_that("unary plus minus spacing", {
  expect_warning(
    styler:::test_collection(
      "targetrwe-dev-style/",
      "unary-plus-minus",
      transformer = targetrwe_dev_style_text
    ),
    NA
  )
})
