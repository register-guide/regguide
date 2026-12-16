# CLAUDE.md

Project instructions for regguide, the R package that turns the Register
Guide's pages (register-guide/registers-guide) into R scripts.

- Same rules as the register guide (see its CLAUDE.md): explain the change to
  Sara first, then Claude commits, opens a PR and squash-merges its own PRs
  when CI is green. Everything committed is in English, with no em-dashes
  (U+2014), and Claude's commits end with a `Co-Authored-By: Claude ...`
  trailer.
- A CRAN submission needs Sara's yes every time, like anything that costs
  money or sends a message to someone.
- Never edit `inst/scripts/` by hand: change the page in the guide and run
  `Rscript data-raw/build-scripts.R path/to/registers-guide`.
- Nothing from Statistics Denmark goes in this repository: no microdata, no
  output, no screenshots.
