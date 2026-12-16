#' Open the R code of a guide page as one script
#'
#' Collects the R code blocks of a page of the Register Guide into one R
#' script, in the order of the page, with the page's headings as RStudio
#' sections (`# Heading ----`). Read the page as well: why each step is there,
#' and the warnings, are on the page, not in the script.
#'
#' @param page The page's name in quotes, as in its web address: `"joins"`
#'   for registerguide.org/joins.html. The whole address works too. Leave
#'   `page` out to pick the page from a list.
#' @param path Optional file to write the script to, such as `"joins.R"`. An
#'   existing file is never overwritten. Without `path`, the script opens in a
#'   new, unsaved RStudio tab, or is printed when R runs outside RStudio.
#'
#' @return A character vector of class `regguide_script`, one element per
#'   line of the script. It is returned invisibly when the script was written
#'   to `path` or opened in RStudio, and visibly otherwise, so that it is
#'   printed. `NULL`, invisibly, if the list from `script()` is closed without
#'   a choice.
#' @seealso [scripts()] for the pages that have a script.
#' @examples
#' script("joins", path = tempfile(fileext = ".R"))
#' @export
script <- function(page, path = NULL) {
  index <- read_index()

  if (missing(page)) {
    page <- pick_page(index)
    if (is.null(page)) {
      return(invisible(NULL))
    }
  } else if (!is_page_name(page)) {
    stop("Write the page name in quotes, e.g. script(\"joins\"). See scripts() for all pages.", call. = FALSE)
  }

  # "https://registerguide.org/joins.html#step-3" and "joins.html" become
  # "joins": remove an anchor (#...), everything up to the last "/", then
  # ".html" at the end.
  page <- sub("\\.html$", "", sub("^.*/", "", sub("#.*$", "", page)))

  if (!page %in% index$page) {
    stop(not_found_message(page, index$page), call. = FALSE)
  }

  lines <- readLines(
    system.file("scripts", paste0(page, ".R"), package = "regguide"),
    encoding = "UTF-8"
  )
  lines <- structure(lines, class = "regguide_script")

  if (!is.null(path)) {
    if (file.exists(path)) {
      stop("'", path, "' already exists. Choose another file name.", call. = FALSE)
    }
    writeLines(lines, path, useBytes = TRUE)
    message("Wrote the script for '", page, "' to ", path)
    return(invisible(lines))
  }

  if (rstudioapi::isAvailable()) {
    rstudioapi::documentNew(paste(lines, collapse = "\n"), type = "r")
    return(invisible(lines))
  }

  # Outside RStudio: returned visibly, so R prints it with the method below.
  lines
}

#' Print a script
#'
#' Prints the script's lines as they are, one per line, so that they can be
#' copied into an editor.
#'
#' @param x A script from [script()].
#' @param ... Not used.
#' @return `x`, invisibly.
#' @export
print.regguide_script <- function(x, ...) {
  cat(x, sep = "\n")
  invisible(x)
}

#' List the guide pages that have a script
#'
#' @return A data frame with one row per page: `page` (the name to give
#'   [script()]), `title` and `kind`. `"recipe"` pages are written to run top
#'   to bottom; `"examples"` pages are collections of separate examples.
#' @examples
#' scripts()
#' @export
scripts <- function() {
  index <- read_index()
  index[, c("page", "title", "kind")]
}

# The list of pages, written by data-raw/build-scripts.R together with the
# scripts themselves.
read_index <- function() {
  utils::read.csv(
    system.file("scripts", "index.csv", package = "regguide"),
    stringsAsFactors = FALSE,
    encoding = "UTF-8"
  )
}

# TRUE for one piece of text that is not empty or NA. script(joins) without
# quotes makes R look for an object called joins, which fails; tryCatch()
# turns that failure into FALSE, so the user gets the message about quotes
# instead of "object not found".
is_page_name <- function(page) {
  tryCatch(
    is.character(page) && length(page) == 1 && !is.na(page) && nzchar(page),
    error = function(e) FALSE
  )
}

# script() with no page: a numbered list in the console to choose from.
pick_page <- function(index) {
  if (!interactive()) {
    stop("Give the page name, e.g. script(\"joins\"). See scripts() for all pages.", call. = FALSE)
  }
  choice <- utils::menu(paste0(index$page, ": ", index$title), title = "Which page?")
  if (choice == 0) NULL else index$page[choice]
}

# Error text for a page name with no script, with the closest names as
# suggestions: names at most 2 letters away (adist() counts the letters that
# must be added, removed or changed), or names that contain what was typed.
not_found_message <- function(page, pages) {
  close <- if (nzchar(page)) pages[utils::adist(page, pages)[1, ] <= 2 | grepl(page, pages, fixed = TRUE)]
  paste0(
    "No script for the page '", page, "'.",
    if (length(close)) paste0(" Did you mean: ", paste(close, collapse = ", "), "?"),
    " See scripts() for all pages."
  )
}
