#' The Target RWE package development style
#'
#' @inheritParams styler::tidyverse_style
#' @family obtain transformers
#' @family style_guides
#' @examples
#' targetrwe_dev_style_text("call( 1)", scope = "spaces")
#' @importFrom purrr partial
#' @export
targetrwe_dev_style <- function(
  scope = "tokens",
  strict = TRUE,
  indent_by = 2L,
  start_comments_with_one_space = FALSE,
  reindention = styler::tidyverse_reindention(),
  math_token_spacing = styler::tidyverse_math_token_spacing()
) {

  transformers <- styler::tidyverse_style(
    scope = scope,
    strict = strict,
    indent_by = indent_by,
    start_comments_with_one_space = start_comments_with_one_space,
    reindention = reindention,
    math_token_spacing = math_token_spacing
  )

  # Update style guide name and version
  transformers$style_guide_name <- "targetrwe_dev_style"
  transformers$style_guide_version <- style_guide_version

  # Replace the transformer with our custom version using partial
  transformers$line_break$style_line_break_around_curly <- partial(
    targetrwe_style_line_break_around_curly,
    strict = strict
  )

  transformers <- list_assign(
    transformers,
    space = list_assign(
      transformers$space,
      remove_space_after_excl = targetrwe_remove_space_after_excl,
      set_space_after_bang_bang = targetrwe_set_space_after_bang_bang,
      remove_space_around_colons = targetrwe_remove_space_around_colons,
      style_space_around_math_token = partial(
        targetrwe_style_space_around_math_token,
        strict = strict,
        zero = math_token_spacing$zero,
        one = math_token_spacing$one
      ),
      remove_space_after_unary_plus_minus_nested =
        targetrwe_remove_space_after_unary_plus_minus_nested
    )
  )

  # Override line break function to preserve binary operator positioning
  transformers$line_break$set_line_break_around_comma_and_or <- partial(
    targetrwe_set_line_break_around_comma_and_or,
    strict = strict
  )

  # Override to allow blank lines after opening brackets
  transformers$
    line_break$
    remove_empty_lines_after_opening_and_before_closing_braces <-
    targetrwe_remove_empty_lines_after_opening_and_before_closing_braces

  # Override to preserve blank lines in multi-line calls
  transformers$line_break$set_line_break_after_opening_if_call_is_multi_line <-
    targetrwe_set_line_break_after_opening_if_call_is_multi_line

  transformers
}

# Read in the package version at package creation time
style_guide_version <- unlist(unname(read.dcf("DESCRIPTION")[, "Version"]))
