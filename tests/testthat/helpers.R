cat("In tests/testthat/helpers-devel-options: ")
styler::cache_deactivate()
options(styler.test_dir_writable = FALSE)

styler_version <- utils::packageDescription("styler", fields = "Version")
