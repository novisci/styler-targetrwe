# Set the `styler.addins_style_transformer` option if the styler.targetrwe
# package is installed. This option is used by the RStudio styler addin to
# control the style that is used
if (requireNamespace("styler.targetrwe", quietly = TRUE)) {
  options(
    styler.addins_style_transformer = "styler.targetrwe::targetrwe_dev_style()"
  )
} else {
  message <- paste0(
    "Caution: the styler.targetrwe package is not installed so formatting ",
    "through styler will default to the tidyverse style"
  )
  cat(message)
}

# Attempt to source `~/.Rprofile`, while ensuring that the library search paths
# are not modified.  Care is taken so that an error that occurs if we are unable
# to read `~/.Rprofile` is caught (e.g. if it doesn't exist), while an error
# that occurs while running the code in `~/.Rprofile` is able to bubble up.
.search_paths <- .libPaths()
tryCatch(
  expr = {
    # Try to open a connection to `~/.Rprofile`, and then source the file.  If
    # an error is thrown when establishing the connection, then create a custom
    # subclass.  An error that occurs when sourcing `rprof_con` is thrown as a
    # regular error.
    rprof_con <- tryCatch(
      expr = {
        suppressWarnings(
          file("~/.Rprofile", "r", encoding = getOption("encoding"))
        )
      },
      error = function(e) {
        rlang::abort(e$message, class = "con_error")
      }
    )
    source(rprof_con)
  },
  # Catch an error that occurred when establishing the connection
  con_error = function(e) {
    invisible(NULL)
  },
  # Ensure that the library search paths are restored
  finally = {
    .libPaths(.search_paths)
  }
)
rm(.search_paths)
