#!/usr/bin/env Rscript

# build-scripts.R - make inst/scripts/ from a checkout of the Register Guide
#
# Usage, from the package folder:
#   Rscript data-raw/build-scripts.R path/to/registers-guide
#
# A page becomes a script when its front matter says so:
#   script: recipe     written to run top to bottom
#   script: examples   a collection of separate examples
# Pages without the field get no script.
#
# The code blocks are read with the guide's own parser, tools/code-blocks.R,
# so the guide's checks and this package agree on what a code block is.
# The rules for each kind of block:
#   ```r                 copied as it is
#   ```r {.dst-only}     copied, with a note that it needs DST's machines
#   ```r {.fragment}     commented out: a piece of code not meant to run alone
#   ```r {.no-check}     commented out: pseudocode
#   ```r {.wrong}        left out: a deliberately wrong example
#   ```r {.local-only}   left out: practice code for your own computer
#   other blocks         left out (mermaid diagrams, html)
# In a set of tabs (::: {.panel-tabset}) the first tab is the code that runs;
# the other tabs are commented out as alternatives. A tab starts at a heading
# directly inside the tabset (not inside a callout in it), and the tabset ends
# at the ::: that closes it, not at the ::: of a callout inside it.
# Headings (##, ###, ####) become RStudio sections, "# Heading ----", but
# only when code follows before the next heading, and not when that code
# already opens with its own section line. "Next steps" and "See also" never
# have code worth a section.
#
# Writes inst/scripts/<page>.R and inst/scripts/index.csv, and deletes the
# scripts of pages that no longer have one.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1 || !dir.exists(args[1])) {
  stop("Usage: Rscript data-raw/build-scripts.R path/to/registers-guide")
}
guide <- normalizePath(args[1])
out_dir <- file.path("inst", "scripts")
if (!dir.exists(out_dir)) {
  stop("Run this from the package folder (where DESCRIPTION is).")
}

source(file.path(guide, "tools", "code-blocks.R")) # extract_blocks()

# The guide version every script is stamped with: date and short commit id.
# The stamp is only true if the checkout has no uncommitted changes.
if (length(system2("git", c("-C", shQuote(guide), "status", "--porcelain", "--untracked-files=no"), stdout = TRUE))) {
  stop("The guide checkout has uncommitted changes: commit or discard them first.")
}
guide_version <- system2("git", c("-C", shQuote(guide), "log", "-1", shQuote("--format=%cs (%h)")), stdout = TRUE)

# The YAML between the first two "---" lines of a page.
front_matter <- function(lines) {
  ends <- which(lines == "---")
  if (length(ends) < 2 || ends[1] != 1) {
    return(list())
  }
  yaml::yaml.load(paste(lines[2:(ends[2] - 1)], collapse = "\n"))
}

is_r <- function(info) grepl("^\\{?\\.?r\\b", info)
has_class <- function(info, class) grepl(paste0("\\.", class, "\\b"), info)
comment_out <- function(code) ifelse(nzchar(code), paste0("# ", code), "#")

# A section line as RStudio shows it in the document outline.
section_line <- function(title) {
  paste0("# ", title, " ", strrep("-", max(4, 76 - nchar(title))))
}

# The files a page reads with readRDS("path/to/...") but does not save itself:
# what the reader must already have before the script can run.
reads_from <- function(code) {
  paths_in <- function(x) {
    unique(unlist(regmatches(x, gregexpr("path/to/[A-Za-z0-9_./-]+\\.rds", x))))
  }
  setdiff(paths_in(code[grepl("readRDS", code)]), paths_in(code[grepl("saveRDS", code)]))
}

page_script <- function(page, lines, meta) {
  blocks <- extract_blocks(lines)
  block_at <- vapply(blocks, function(b) b$start, integer(1))

  # Lines inside a code block, so that "# comment" lines in R code are not
  # mistaken for headings.
  inside <- logical(length(lines))
  for (b in blocks) {
    inside[b$start:(b$start + length(b$code) + 1)] <- TRUE
  }

  body <- character()
  pending_heading <- NULL # written only once a code block follows
  in_tabs <- FALSE
  tab_no <- 0
  tab_name <- ""
  depth <- 0 # how many ::: divs (callouts, tabsets) the line is inside
  tabs_depth <- 0 # the depth just inside the tabset

  for (i in seq_along(lines)) {
    line <- lines[i]

    if (!inside[i]) {
      if (grepl("^:::+ *[^:[:space:]]", line)) {
        # A div opens: "::: {.callout-note}", "::: {.panel-tabset}" ...
        depth <- depth + 1
        if (grepl("^:::+ *\\{\\.panel-tabset", line)) {
          in_tabs <- TRUE
          tab_no <- 0
          tabs_depth <- depth
        }
      } else if (grepl("^:::+ *$", line)) {
        # A div closes; if it is the tabset's own, the tabs end here.
        if (in_tabs && depth == tabs_depth) in_tabs <- FALSE
        depth <- depth - 1
      } else if (grepl("^#{2,4} ", line)) {
        title <- sub(" *\\{[^}]*\\}$", "", sub("^#+ ", "", line))
        if (in_tabs && depth == tabs_depth) {
          tab_no <- tab_no + 1
          tab_name <- title
        } else {
          pending_heading <- if (title %in% c("Next steps", "See also")) NULL else title
        }
      }
    }

    j <- match(i, block_at)
    if (is.na(j)) next
    info <- blocks[[j]]$info
    code <- blocks[[j]]$code
    if (!is_r(info) || has_class(info, "wrong") || has_class(info, "local-only")) next

    # Many blocks already open with their own section line ("# Step 1 ----");
    # the page heading would then be a second one saying the same.
    if (!is.null(pending_heading) && !grepl("^# .*-{4,}$", code[1])) {
      body <- c(body, "", section_line(pending_heading), "")
    }
    pending_heading <- NULL

    if (in_tabs && tab_no == 1) {
      body <- c(body, paste0("# Tab \"", tab_name, "\" on the page"))
    }
    if (in_tabs && tab_no > 1) {
      body <- c(body, paste0("# Alternative (tab \"", tab_name, "\" on the page): use it instead of the code above if it fits your project"))
      code <- comment_out(code)
    } else if (has_class(info, "fragment")) {
      body <- c(body, "# A piece of code shown on its own on the page, not meant to run by itself:")
      code <- comment_out(code)
    } else if (has_class(info, "no-check")) {
      body <- c(body, "# Pseudocode on the page, not runnable as it stands:")
      code <- comment_out(code)
    }
    if (has_class(info, "dst-only")) {
      body <- c(body, "# Needs DST's machines (paths on E:)")
    }
    body <- c(body, code, "")
  }

  all_code <- unlist(lapply(blocks, function(b) b$code))
  reads <- reads_from(all_code)
  kind_line <- switch(meta$script,
    recipe = "# Written to run top to bottom, once the paths point at your own files.",
    examples = "# Separate examples from the page: not meant to run top to bottom."
  )

  c(
    paste0("# ", meta$title),
    paste0("# From https://registerguide.org/", page, ".html, guide version ", guide_version),
    kind_line,
    if (length(reads)) c("# Starts from files that earlier steps save:", paste0("#   ", reads)),
    "# Read the page first: why each step is there, and the warnings, are on the",
    "# page, not in this script.",
    "# Code: MIT license, (c) Register Guide authors.",
    "",
    body
  )
}

pages <- sub("\\.qmd$", "", list.files(guide, pattern = "\\.qmd$"))
index <- data.frame(page = character(), title = character(), kind = character())

for (page in pages) {
  lines <- readLines(file.path(guide, paste0(page, ".qmd")), warn = FALSE, encoding = "UTF-8")
  meta <- front_matter(lines)
  if (is.null(meta$script)) next
  if (!meta$script %in% c("recipe", "examples")) {
    stop(page, ".qmd: script: must be recipe or examples, not '", meta$script, "'")
  }
  script_lines <- page_script(page, lines, meta)
  # Two blank lines in a row come from a heading after a block; keep one.
  script_lines <- script_lines[!(script_lines == "" & c(FALSE, head(script_lines, -1) == ""))]
  writeLines(script_lines, file.path(out_dir, paste0(page, ".R")), useBytes = TRUE)
  index[nrow(index) + 1, ] <- c(page, meta$title, meta$script)
}

# Scripts of pages that no longer have the field.
old <- setdiff(sub("\\.R$", "", list.files(out_dir, pattern = "\\.R$")), index$page)
if (length(old)) file.remove(file.path(out_dir, paste0(old, ".R")))

write.csv(index, file.path(out_dir, "index.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("Wrote", nrow(index), "scripts from the guide at", guide_version, "\n")
if (length(old)) cat("Removed:", old, "\n")
