test_that("scripts() lists the pages with a script", {
  pages <- scripts()
  expect_s3_class(pages, "data.frame")
  expect_named(pages, c("page", "title", "kind"))
  expect_gt(nrow(pages), 0)
  expect_true(all(pages$kind %in% c("recipe", "examples")))
})

test_that("the list and the script files match", {
  listed <- scripts()$page
  files <- sub("\\.R$", "", list.files(system.file("scripts", package = "regguide"), pattern = "\\.R$"))
  expect_setequal(files, listed)
})

test_that("every script comes from the same guide version", {
  versions <- vapply(scripts()$page, function(page) {
    lines <- readLines(system.file("scripts", paste0(page, ".R"), package = "regguide"), n = 2)
    sub(".*guide version ", "", lines[2])
  }, character(1))
  expect_length(unique(versions), 1)
})

test_that("script() writes the page's script to a file", {
  path <- tempfile(fileext = ".R")
  expect_message(lines <- script("joins", path = path), "Wrote")
  expect_s3_class(lines, "regguide_script")
  expect_equal(readLines(path), unclass(lines))
  expect_match(lines[2], "registerguide.org/joins.html", fixed = TRUE)
})

test_that("script() never overwrites a file", {
  path <- tempfile(fileext = ".R")
  writeLines("my own code", path)
  expect_error(script("joins", path = path), "already exists")
  expect_equal(readLines(path), "my own code")
})

test_that("outside RStudio the script is returned visibly and printed as it is", {
  skip_if(rstudioapi::isAvailable())
  result <- withVisible(script("joins"))
  expect_true(result$visible)
  expect_equal(capture.output(print(result$value)), unclass(result$value))
})

test_that("the page name must be in quotes, one name, not empty", {
  expect_error(script(joins), "Write the page name in quotes")
  expect_error(script(case-control), "Write the page name in quotes")
  expect_error(script(""), "Write the page name in quotes")
  expect_error(script(NA_character_), "Write the page name in quotes")
  expect_error(script(c("joins", "cancer")), "Write the page name in quotes")
  page <- "joins"
  expect_equal(
    suppressMessages(script(page, path = tempfile(fileext = ".R"))),
    suppressMessages(script("joins", path = tempfile(fileext = ".R")))
  )
})

test_that("the page's web address works too", {
  expect_equal(
    suppressMessages(script("https://registerguide.org/joins.html", path = tempfile(fileext = ".R"))),
    suppressMessages(script("joins", path = tempfile(fileext = ".R")))
  )
  expect_equal(
    suppressMessages(script("joins.html#follow-up-time", path = tempfile(fileext = ".R"))),
    suppressMessages(script("joins", path = tempfile(fileext = ".R")))
  )
  expect_error(script("https://registerguide.org/"), "No script for the page ''. See")
  expect_equal(
    suppressMessages(script("joins.html", path = tempfile(fileext = ".R"))),
    suppressMessages(script("joins", path = tempfile(fileext = ".R")))
  )
})

test_that("an unknown page gives the closest names", {
  expect_error(script("jions"), "Did you mean: joins")
  expect_error(script("not-a-page"), "No script for the page 'not-a-page'")
})
