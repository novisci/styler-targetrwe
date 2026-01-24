# helpers.R - General test setup and debugging utilities

# Disable styler's caching during tests to ensure consistent results
styler::cache_deactivate()

# Prevent styler from automatically overwriting golden test output files when
# running `test()`. This way updating those files has to be a conscious choice
# and reduces the chance of accidentally committing a change to a test case
# (note: use `refresh_style_test_outputs` as a convenience function to
# purposefully format the test output files)
options(styler.test_dir_writable = FALSE)

# Helper function to inspect golden test file updates
#
# When a style test fails, you can run this function to re-apply the styler
# to all *-out.R files. Then use `git diff tests/testthat/targetrwe-dev-style/`
# to see exactly what changed.
#
# This is useful because when `styler.test_dir_writable` is `FALSE`, failing
# tests don't show you the actual vs expected diff directly.
refresh_style_test_outputs <- function() {
  # Find all expected output files (excluding the *-in.R input files)
  out_files <- list.files(
    testthat::test_path("targetrwe-dev-style"),
    pattern = "-out\\.R$",
    full.names = TRUE
  )
  # Temporarily enable writing so styler can update the files
  withr::with_options(
    list(styler.test_dir_writable = TRUE),
    targetrwe_dev_style_file(out_files)
  )
}
