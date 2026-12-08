testthat::test_that("R sources contain no CJK copy", {
  files <- list.files(file.path(project_test_root, "R"), pattern = "\\.[Rr]$", full.names = TRUE)
  cjk <- "[一-鿿]"
  hits <- character()
  for (path in files) {
    lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
    bad <- grep(cjk, lines, perl = TRUE)
    if (length(bad)) {
      hits <- c(hits, sprintf("%s:%s: %s", basename(path), bad[[1L]], substr(lines[[bad[[1L]]]], 1L, 100L)))
    }
  }
  testthat::expect_identical(hits, character())
})
