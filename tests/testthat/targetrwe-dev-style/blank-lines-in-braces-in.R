# Test: blank line after opening brace is preserved
my_function <- function(x) {

  x + 1
}

# Test: blank line with a following comment after opening brace is preserved
my_function <- function(x) {

  # Do something
  x + 1
}

# Test: blank line before closing brace is removed
another_function <- function(x) {
  x + 1

}

# Test: multiple blank lines after opening brace reduced to one
multi_blank <- function(x) {



  x + 1
}

# Test: no blank lines stays unchanged
no_blanks <- function(x) {
  x + 1
}
