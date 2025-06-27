cat("In tests/testthat/helpers-devel-options: ")
styler::cache_deactivate()

styler_version <- utils::packageDescription("styler", fields = "Version")
