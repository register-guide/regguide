## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes for the reviewer

* `script()` prints the script with `cat()` when R runs outside 'RStudio'.
  Printing the script is the function's purpose there, not an information
  message; inside 'RStudio' it opens the script in a new editor tab instead.
* Nothing is written to the user's files unless `script()` is given a `path`,
  and an existing file is never overwritten. The examples write to
  `tempdir()`.
