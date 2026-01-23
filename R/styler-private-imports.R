# Internal functions copied from the styler package
#
# These functions are copied from the styler package to avoid using the `:::`
# operator to access unexported functions. This approach ensures R CMD check
# compliance while maintaining the necessary functionality.

# Copied from styler:::lag. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/compat-dplyr.R#L1
lag <- function(x, n = 1L, default = NA) {
  xlen <- length(x)
  n <- pmin(n, xlen)
  c(rep(default, n), x[seq_len(xlen - n)])
}

# Copied from styler:::lead. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/compat-dplyr.R#L7
lead <- function(x, n = 1L, default = NA) {
  xlen <- length(x)
  n <- pmin(n, xlen)
  c(x[-seq_len(n)], rep(default, n))
}

# Copied from styler:::last. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/compat-dplyr.R#L45
last <- function(x) {
  x[[length(x)]]
}

# Copied from styler:::is_curly_expr. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/expr-is.R#L22
is_curly_expr <- function(pd) {
  if (is.null(pd)) {
    return(FALSE)
  }
  pd$token[1L] == "'{'"
}

# Copied from styler:::previous_non_comment. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/utils-navigate-nest.R#L27
previous_non_comment <- function(pd, pos) {
  if (length(pos) < 1L || is.na(pos) || pos > nrow(pd)) {
    return(integer(0L))
  }
  candidates <- rlang::seq2(1L, pos - 1L)
  if (all(candidates %in% which(pd$token == "COMMENT"))) {
    return(integer(0L))
  }
  last(setdiff(candidates, which(pd$token == "COMMENT")))
}

# Copied from styler:::subset_token_opening. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/token-define.R#L73
subset_token_opening <- c("'['", "LBB")

# Copied from styler:::is_function_call. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/expr-is.R
is_function_call <- function(pd) {
  if (is.null(pd)) {
    return(FALSE)
  }
  if (is.na(pd$token_before[2L])) {
    return(FALSE)
  }
  pd$token_before[2L] == "SYMBOL_FUNCTION_CALL"
}

# Copied from styler:::is_subset_expr. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/expr-is.R
is_subset_expr <- function(pd) {
  if (is.null(pd) || nrow(pd) == 1L) {
    return(FALSE)
  }
  pd$token[2L] %in% subset_token_opening
}

# Copied from styler:::next_non_comment. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/utils-navigate-nest.R
next_non_comment <- function(pd, pos) {
  if (length(pos) < 1L || is.na(pos) || pos >= nrow(pd)) {
    return(integer(0L))
  }
  candidates <- rlang::seq2(pos + 1L, nrow(pd))
  if (all(candidates %in% which(pd$token == "COMMENT"))) {
    return(integer(0L))
  }
  setdiff(candidates, which(pd$token == "COMMENT"))[1L]
}

# Copied from styler:::pd_multi_line. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/nest-is.R
pd_multi_line <- function(pd) {
  sum(pd$multi_line, pd$lag_newlines)
}

# Copied from styler:::pd_is_multi_line. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/nest-is.R
pd_is_multi_line <- function(pd) {
  pd_multi_line(pd) > 0L
}

# Copied from styler:::find_line_break_position_in_multiline_call. See
# https://github.com/r-lib/styler/blob/rc-1.11.0/R/rules-line-breaks.R
find_line_break_position_in_multiline_call <- function(pd) {
  candidate <- (which(pd$token == "EQ_SUB") - 1L)[1L]
  if (is.na(candidate)) {
    3L
  } else {
    candidate
  }
}
