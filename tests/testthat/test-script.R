test_that("scripts() lists the pages with a script", {
  pages <- scripts()
  expect_s3_class(pages, "data.frame")
  expect_named(pages, c("page", "title", "kind"))
  expect_gt(nrow(pages), 0)
  expect_true(all(pages$kind %in% c("recipe", "examples")))
})

test_that("every page in the list has its script file", {
  files <- system.file("scripts", paste0(scripts()$page, ".R"), package = "regguide")
  expect_true(all(nzchar(files)))
})

test_that("script() writes the page's script to a file", {
  path <- tempfile(fileext = ".R")
  expect_message(lines <- script("joins", path = path), "Wrote")
  expect_equal(readLines(path), lines)
  expect_match(lines[2], "registerguide.org/joins.html", fixed = TRUE)
})

test_that("script() never overwrites a file", {
  path <- tempfile(fileext = ".R")
  writeLines("my own code", path)
  expect_error(script("joins", path = path), "already exists")
  expect_equal(readLines(path), "my own code")
})

test_that("the page name must be in quotes", {
  expect_error(script(joins), "Write the page name in quotes")
  expect_error(script(case-control), "Write the page name in quotes")
  page <- "joins"
  expect_equal(
    suppressMessages(script(page, path = tempfile(fileext = ".R"))),
    suppressMessages(script("joins", path = tempfile(fileext = ".R")))
  )
})

test_that("an unknown page gives the closest names", {
  expect_error(script("jions"), "Did you mean: joins")
  expect_error(script("not-a-page"), "No script for the page 'not-a-page'")
})
