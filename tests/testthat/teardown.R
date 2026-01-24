# teardown.R - Runs after all tests complete

# Show debug tip in interactive sessions to help with failing style tests
if (interactive()) {
  message(
    "\n--- DEBUG TIP ---\n",
    "If the style tests failed, run `refresh_style_test_outputs()` to ",
    "re-apply styling to the *-out.R files, then use `git diff` to see what ",
    "changed."
  )
}
