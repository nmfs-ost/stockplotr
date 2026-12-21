test_that("documented defaults are generated from function formals", {
  r_files <- list.files(
    test_path("..", "..", "R"),
    pattern = "[.]R$",
    full.names = TRUE
  )

  default_lines <- unlist(lapply(r_files, function(file) {
    grep(
      "^#'.*[Dd][Ee][Ff][Aa][Uu][Ll][Tt](:|[[:space:]]*=)",
      readLines(file),
      value = TRUE
    )
  }))

  expect_true(length(default_lines) > 0)
  expect_true(all(grepl("`r paste\\(deparse\\(formals\\(", default_lines)))
})
