# Test cases for targetrwe_style_line_break_around_curly function
#
# Should preserve else statements on separate lines rather than moving them
# after closing braces

# Case 1: else on same line as } (styler would keep this format)
if (condition) {
  do_something()
} else {
  do_something_else()
}

# Case 2: else on separate line (our function should preserve this, styler would
# move it)
{
  if (condition) {
    do_something()
  }
  else {
    do_something_else()
  }
}

# Case 3: nested if/else with mixed formatting
{
  if (x > 0) {
    if (y > 0) {
      positive_both()
    } else {
      positive_x_only()
    }
  }
  else {
    negative_x()
  }
}

# Case 4: else if on separate lines
{
  if (condition1) {
    action1()
  }
  else if (condition2) {
    action2()
  }
  else {
    default_action()
  }
}

# Case 5: function definition with else on separate line
calculate <- function(x) {
  if (x > 0) {
    x * 2
  }
  else {
    0
  }
}

# Case 6: single line if/else (should remain unchanged)
if (simple) result <- 1 else result <- 0

# Case 7: complex nested structure
process_data <- function(data) {
  if (is.null(data)) {
    stop("Data cannot be null")
  }
  else if (nrow(data) == 0) {
    warning("Empty data frame")
    data.frame()
  }
  else {
    if (ncol(data) > 5) {
      data[, 1:5]
    }
    else {
      data
    }
  }
}

# Case 8: for loop with else-like constructs (should not be affected)
for (i in 1:10) {
  if (i %% 2 == 0) {
    print(i)
  }
  else {
    next
  }
}

# Case 9: while loop with if/else
while (condition) {
  if (check()) {
    break
  }
  else {
    continue_processing()
  }
}
