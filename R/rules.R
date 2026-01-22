# Formats curly braces with line breaks, with Target RWE-specific modifications.
#
# Based on `style_line_break_around_curly` from styler. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/rules-line-breaks.R#L151
#
# Differences from upstream:
#
# 1. After opening brace `{`: allows up to 1 blank line (2 newlines) rather than
#    forcing exactly 1 newline. This preserves intentional visual separation at
#    the start of function bodies.
#
# 2. Before closing brace `}`: always removes blank lines (forces exactly 1
#    newline), same as upstream strict mode.
#
# 3. Else handling: the upstream logic that moves `else` to the same line as `}`
#    is removed entirely, allowing `else` to remain on its own line when the
#    author prefers that style.
targetrwe_style_line_break_around_curly <- function(strict, pd) {
  if (is_curly_expr(pd)) {
    n_row <- nrow(pd)
    if (n_row > 2L) {
      opening_before <- pd$token == "'{'"
      closing_before <- pd$token == "'}'"

      # Tokens immediately after opening brace: allow up to 1 blank line (2
      # newlines)
      after_opening <- lag(opening_before, default = FALSE)
      pd$lag_newlines[after_opening] <- pmin(2L, pmax(1L, pd$lag_newlines[after_opening]))

      # Before closing brace: no blank lines allowed (exactly 1 newline)
      pd$lag_newlines[closing_before] <- ifelse(
        pd$token[closing_before] == "COMMENT",
        pmin(1L, pd$lag_newlines[closing_before]),
        1L
      )
    } else if (n_row == 2L) {
      # pd represents {}
      pd$lag_newlines[2L] <- 0L
    }
  }
  # Remove the else-handling logic entirely to allow else on own lines
  pd
}

# Reduces multiple spaces after exclamation marks to single spaces while
# preserving 0-1 spaces.
#
# Based on `remove_space_after_excl`, but relaxed to allow zero or one spaces
# after an exclamation point rather than requiring exactly zero spaces. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/rules-spaces.R#L318
targetrwe_remove_space_after_excl <- function(pd_flat) {
  excl <- (pd_flat$token == "'!'") &
    (pd_flat$token_after != "'!'") &
    (pd_flat$newlines == 0L)
  # If there are 2+ spaces, reduce to 1; otherwise leave as-is
  pd_flat$spaces[excl & pd_flat$spaces >= 2L] <- 1L
  pd_flat
}

# Reduces multiple spaces after bang-bang (!!) and bang-bang-bang (!!!) to
# single spaces while preserving 0-1 spaces.
#
# Based on `set_space_after_bang_bang` but relaxed to allow zero or one spaces
# after bang-bang operators rather than requiring exactly zero spaces. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/rules-spaces.R
targetrwe_set_space_after_bang_bang <- function(pd_flat) {
  last_bang <- (pd_flat$token == "'!'") &
    (pd_flat$token_after != "'!'") &
    (pd_flat$newlines == 0L) &
    (pd_flat$token_before == "'!'")

  # If there are 2+ spaces, reduce to 1; otherwise leave as-is
  pd_flat$spaces[last_bang & pd_flat$spaces >= 2L] <- 1L
  pd_flat
}

# Reduces multiple spaces around colon operators (:, ::, :::) to single spaces
# while preserving 0-1 spaces.
#
# Based on `remove_space_around_colons` but relaxed to allow zero or one spaces
# around colon-like operators (i.e. `:`, `::`, and `:::`) rather than requiring
# exactly zero spaces. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/rules-spaces.R#L349
targetrwe_remove_space_around_colons <- function(pd_flat) {

  # Identify colon-type operators. `"NS_GET"` corresponds to `::` and
  # `"NS_GET_INT"` corresponds to `:::`
  colon_tokens <- c("':'", "NS_GET", "NS_GET_INT")
  one_two_or_three_col_after <- pd_flat$token %in% colon_tokens

  # Use `lead` to shift the logical vector forward by one position. This
  # identifies tokens that come before colon operators. E.g. if position 3 has a
  # colon, `lead` makes position 2 `TRUE`
  one_two_or_three_col_before <- lead(
    x       = one_two_or_three_col_after,
    default = FALSE
  )

  # Combine to identify both colon operators AND tokens immediately before them
  col_around <- one_two_or_three_col_before | one_two_or_three_col_after

  # If there are 2+ spaces around colons, reduce to 1; otherwise leave as-is
  is_col_around_and_multiple <- (
    col_around
    & (pd_flat$newlines == 0L)
    & (pd_flat$spaces >= 2L)
  )
  pd_flat$spaces[is_col_around_and_multiple] <- 1L
  pd_flat
}

# Custom function to preserve line break styles around binary operators. Removes
# the binary operator line break manipulation from the original styler function
# but keeps the assignment operator handling.
#
# Based on
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/rules-line-breaks.R#L123
targetrwe_set_line_break_around_comma_and_or <- function(pd, strict) {
  # Remove the first section that moves binary operators (||, &&, |, &, commas)
  # Keep only the assignment operator handling from the original function
  comma_with_line_break_that_can_be_moved_two_tokens_left <- which(
    (pd$token == "EQ_SUB") &
      (pd$lag_newlines > 0L) &
      (pd$token_before != "COMMENT") &
      !(lag(pd$token) %in% subset_token_opening)
  )

  pd$lag_newlines[comma_with_line_break_that_can_be_moved_two_tokens_left] <- 0L
  token_before <- map_int(
    comma_with_line_break_that_can_be_moved_two_tokens_left,
    previous_non_comment,
    pd = pd
  )
  pd$lag_newlines[token_before] <- 1L

  pd
}
