# Test cases for targetrwe_set_line_break_around_comma_and_or function
# Should preserve line breaks around && and || operators

# Case 1: && operator with line break (should be preserved)
is_intervals_list <- (
  is.null(names(intervals))
  && (length(intervals) >= 1L)
  && is.list(intervals[[1L]])
)

# Case 2: || operator with line break (should be preserved)
is_valid <- (
  is.null(x)
  || is.character(x)
  || is.numeric(x)
)

# Case 3: Mixed && and || with line breaks (should be preserved)
condition <- (
  x > 0
  && y < 10
  || z == 5
    && w != 0
)

# Case 4: && operator at end of line (should be preserved)
is_intervals_list2 <- (
  is.null(names(intervals)) &&
    (length(intervals) >= 1L) &&
    is.list(intervals[[1L]])
)

# Case 5: || operator at end of line (should be preserved)
is_valid2 <- (
  is.null(x) ||
    is.character(x) ||
    is.numeric(x)
)

# Case 6: Mixed operators at end of line (should be preserved)
condition2 <- (
  x > 0 &&
    y < 10 ||
    z == 5 &&
      w != 0
)

# Case 7: Single line && (should remain unchanged)
result <- a && b && c

# Case 8: Single line || (should remain unchanged)
check <- x || y || z

# Case 9: Complex expression with parentheses and line breaks
complex_check <- (
  !is.null(data)
  && nrow(data) > 0
  && ncol(data) > 1
  && (
      "id" %in% names(data)
      || "name" %in% names(data)
    )
)

# Case 10: Function call with && line breaks
if (
  is.data.frame(df)
  && nrow(df) > 0
  && all(required_cols %in% names(df))
) {
  process_data(df)
}

# Case 11: Function call with operators at end of line
if (
  is.data.frame(df) &&
    nrow(df) > 0 &&
    all(required_cols %in% names(df))
) {
  process_data(df)
}

# Case 12: Nested conditions with line breaks
nested <- (
  condition1
  && (
      subcondition1
      || subcondition2
    )
  && condition3
)

# Case 13: Nested conditions with operators at end of line
nested2 <- (
  condition1 &&
    (
      subcondition1 ||
        subcondition2
    ) &&
    condition3
)
