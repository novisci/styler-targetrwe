#' Like [styler::style_dir()], but `style` defaulting to `targetrwe_dev_style`
#'
#' See [styler::style_dir()] for details, examples and more.
#' @inheritParams styler::style_dir
#' @export
targetrwe_dev_style_dir <- function(path = ".",
                                    ...,
                                    style = targetrwe_dev_style,
                                    transformers = style(...),
                                    filetype = c("R", "Rprofile"),
                                    recursive = TRUE,
                                    exclude_files = NULL,
                                    exclude_dirs = c("packrat", "renv"),
                                    include_roxygen_examples = TRUE,
                                    base_indention = 0,
                                    dry = "off") {
  styler::style_dir(
    path = path,
    ...,
    transformers = transformers,
    filetype = filetype,
    recursive = recursive,
    exclude_files = exclude_files,
    exclude_dirs = exclude_dirs,
    include_roxygen_examples = include_roxygen_examples,
    base_indention = base_indention,
    dry = dry
  )
}

#' Like [styler::style_file()], but `style` defaulting to `targetrwe_dev_style`
#'
#' See [styler::style_file()] for details, examples and more.
#' @inheritParams styler::style_file
#' @export
targetrwe_dev_style_file <- function(path,
                                     ...,
                                     style = targetrwe_dev_style,
                                     transformers = style(...),
                                     include_roxygen_examples = TRUE,
                                     base_indention = 0,
                                     dry = "off") {
  styler::style_file(
    path, ...,
    style = style, transformers = transformers,
    include_roxygen_examples = include_roxygen_examples,
    base_indention = base_indention,
    dry = dry
  )
}

#' Like [styler::style_pkg()], but `style` defaulting to `targetrwe_dev_style`
#'
#' See [styler::style_pkg()] for details, examples and more.
#' @inheritParams styler::style_pkg
#' @export
targetrwe_dev_style_pkg <- function(pkg = ".",
                                    ...,
                                    style = targetrwe_dev_style,
                                    transformers = style(...),
                                    filetype = c("R", "Rprofile"),
                                    exclude_files = "R/RcppExports.R",
                                    exclude_dirs = c("packrat", "renv"),
                                    include_roxygen_examples = TRUE,
                                    base_indention = 0,
                                    dry = "off") {
  styler::style_pkg(
    pkg = pkg,
    ...,
    style = style,
    transformers = transformers,
    filetype = filetype,
    exclude_files = exclude_files,
    exclude_dirs = exclude_dirs,
    include_roxygen_examples = include_roxygen_examples,
    base_indention = base_indention,
    dry = dry
  )
}


#' Like [styler::style_text()], but `style` defaulting to `targetrwe_dev_style`
#'
#' See [styler::style_text()] for details, examples and more.
#' @inheritParams styler::style_text
#' @export
targetrwe_dev_style_text <- function(text,
                                     ...,
                                     style = targetrwe_dev_style,
                                     transformers = style(...),
                                     include_roxygen_examples = TRUE,
                                     base_indention = 0) {
  styler::style_text(text, ...,
    style = style, transformers = transformers,
    include_roxygen_examples = include_roxygen_examples,
    base_indention = base_indention
  )
}
