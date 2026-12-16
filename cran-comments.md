## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes for the reviewer

* Nothing is written to the user's files unless `script()` is given a `path`,
  and an existing file is never overwritten. The examples write to
  `tempdir()`.
* There is no published paper or book behind the package, so the
  Description has no reference. The source of the scripts is the Register
  Guide website, <https://registerguide.org>, which is cited there.
