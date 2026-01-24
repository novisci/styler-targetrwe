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
      pd$lag_newlines[after_opening] <- pmin(
        2L,
        pmax(1L, pd$lag_newlines[after_opening])
      )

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

# Formats blank lines around brackets, with Target RWE-specific modifications.
#
# Based on `remove_empty_lines_after_opening_and_before_closing_braces` from
# styler. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/rules-line-breaks.R
#
# Differences from upstream:
#
# 1. After opening brackets `(`, `[`, `[[`: allows up to 1 blank line (2
#    newlines) rather than always forcing exactly 1 newline. This preserves
#    intentional visual separation at the start of bracketed content.
#
# 2. Before closing brackets: unchanged, blank lines are removed.
targetrwe_remove_empty_lines_after_opening_and_before_closing_braces <- function(pd) { # nolint: line_length_linter.
  opening_braces <- c("'('", "'['", "LBB")
  closing_braces <- c("')'", "']'")

  # After all opening brackets: allow up to 1 blank line (2 newlines)
  opening_after <- pd$token %in% opening_braces
  if (any(opening_after)) {
    after_opening <- lag(opening_after, default = FALSE)
    pd$lag_newlines[after_opening] <- pmin(2L, pd$lag_newlines[after_opening])
  }

  # Before all closing brackets: remove blank lines
  pd$lag_newlines[pd$token %in% closing_braces & pd$lag_newlines > 1L] <- 1L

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

# Custom math token spacing that doesn't add space after unary +/- operators.
#
# Based on `style_space_around_math_token` but modified to preserve original
# spacing after unary plus and minus operators. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/rules-spaces.R
#
# For binary operators (like `a + b`), spacing is handled normally.
# For unary operators (like `-x` or `y <- -x`), we don't add space after.
#
# Unary operators are detected by checking if token_before indicates they
# cannot be binary (i.e., nothing valid on the left side for binary operation).
targetrwe_style_space_around_math_token <- function(
  pd_flat,
  strict,
  zero,
  one
) {
  # Tokens that can precede a unary +/- (i.e., cannot be right operand)
  # These include: nothing, operators, assignment, opening delimiters, comma
  unary_context_tokens <- c(
    "",                # Start of expression
    "'('", "'['", "'{'",  # Opening delimiters
    "','",             # Comma
    "LEFT_ASSIGN", "EQ_ASSIGN", "'='",  # Assignment
    "AND", "OR", "AND2", "OR2",  # Logical operators
    "'+'", "'-'", "'*'", "'/'", "'^'", "':'",  # Math operators
    "SPECIAL",         # Infix operators like %*%, %in%
    "GT", "GE", "LT", "LE", "EQ", "NE",  # Comparison
    "'!'", "'~'"       # Other unary operators
  )

  # Identify +/- tokens
  is_plus_minus <- pd_flat$token %in% c("'+'", "'-'")

  # A +/- is unary if:
  # 1. It's the first token (row 1) - start of expression, OR
  # 2. token_before is in unary context (operators, delimiters, etc.)
  is_first_token <- seq_len(nrow(pd_flat)) == 1L
  is_unary <- is_plus_minus &
    (is_first_token | pd_flat$token_before %in% unary_context_tokens)

  # For all tokens in 'zero' (like ^), set 0 spaces around them
  if (any(pd_flat$token %in% zero)) {
    op_after <- pd_flat$token %in% zero
    op_before <- lead(op_after, default = FALSE)
    idx_before <- op_before & (pd_flat$newlines == 0L)
    idx_after <- op_after & (pd_flat$newlines == 0L)
    pd_flat$spaces[idx_before] <- 0L
    pd_flat$spaces[idx_after] <- 0L
  }

  # For tokens in 'one' (+, -, *, /), set 1 space around them
  # BUT skip setting space AFTER unary +/-
  if (any(pd_flat$token %in% one)) {
    op_after <- pd_flat$token %in% one
    op_before <- lead(op_after, default = FALSE)
    idx_before <- op_before & (pd_flat$newlines == 0L)
    idx_after <- op_after & (pd_flat$newlines == 0L)

    # Don't modify space after unary operators
    idx_after_not_unary <- idx_after & !is_unary

    if (strict) {
      pd_flat$spaces[idx_before] <- 1L
      pd_flat$spaces[idx_after_not_unary] <- 1L
    } else {
      pd_flat$spaces[idx_before] <- pmax(pd_flat$spaces[idx_before], 1L)
      pd_flat$spaces[idx_after_not_unary] <- pmax(
        pd_flat$spaces[idx_after_not_unary], 1L
      )
    }
  }

  pd_flat
}

# Reduces multiple spaces after unary plus (+) and minus (-) to single spaces
# while preserving 0-1 spaces.
#
# Based on `remove_space_after_unary_plus_minus_nested` but relaxed to allow
# zero or one spaces after unary operators rather than requiring exactly zero
# spaces. This preserves intentional spacing like `- c("a", "b")`. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/rules-spaces.R
targetrwe_remove_space_after_unary_plus_minus_nested <- function(pd) {
  if (any(pd$token[1L] %in% c("'+'", "'-'"))) {
    # If there are 2+ spaces, reduce to 1; otherwise leave as-is
    if (pd$spaces[1L] >= 2L) {
      pd$spaces[1L] <- 1L
    }
  }
  pd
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

# Sets line breaks after opening brackets in multi-line calls, with Target
# RWE-specific modifications.
#
# Based on `set_line_break_after_opening_if_call_is_multi_line` from styler. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/rules-line-breaks.R
#
# Differences from upstream:
#
# 1. When setting line breaks at break positions, uses pmax(1L, ...) instead of
#    forcing to exactly 1L. This preserves intentional blank lines (2 newlines)
#    after opening brackets while still ensuring at least 1 newline.
targetrwe_set_line_break_after_opening_if_call_is_multi_line <- function(
  pd,
  except_token_after = NULL,
  except_text_before = NULL,
  force_text_before = NULL
) {
  if (!is_function_call(pd) && !is_subset_expr(pd)) {
    return(pd)
  }
  idx <- length(pd$child[[1L]]$text)
  has_force_text_before <- pd$child[[1L]]$text[idx] %in% force_text_before &&
    pd$child[[1L]]$token[idx] == "SYMBOL_FUNCTION_CALL"
  if (has_force_text_before) {
    break_pos <- c(
      which(lag(pd$token %in% c("','", "COMMENT"))),
      nrow(pd)
    )
  } else {
    if (!any(pd$lag_newlines[rlang::seq2(3L, nrow(pd))] > 0L)) {
      return(pd)
    }
    break_pos <- find_line_break_position_in_multiline_call(pd)
    idx_nested <- next_non_comment(pd, 2L)
    if (pd_is_multi_line(pd$child[[idx_nested]]) && sum(pd$lag_newlines) > 0L) {
      break_pos <- c(break_pos, idx_nested)
    }
  }
  exception_pos <- c(
    which(pd$token %in% except_token_after),
    ifelse(last(pd$child[[1L]]$text) %in% except_text_before, break_pos, NA)
  )
  # Target RWE modification: use pmax to preserve blank lines (lag_newlines > 1)
  pos_to_update <- setdiff(break_pos, exception_pos)
  pd$lag_newlines[pos_to_update] <- pmax(1L, pd$lag_newlines[pos_to_update])
  if (has_force_text_before) {
    first_arg <- which(pd$token == "expr")[2L]
    if (lag(pd$token)[first_arg] != "COMMENT") {
      pd$lag_newlines[first_arg] <- 0L
    }
  }
  pd
}
