## Test environments

* local macOS 27.2 (aarch64), R 4.6.0
* GitHub Actions: macOS, Windows and Ubuntu (R release); Ubuntu (R devel, R oldrel-1)
* win-builder: R-devel <!-- TODO: fill in after devtools::check_win_devel() -->
* mac-builder: macOS 26.6 (aarch64), R 4.6.1 Patched (R-release)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Reverse dependencies

This is a new release, so there are no reverse dependencies.

## Additional comments

* Parts of the code are derived from the CRAN package 'tstools'. Its authors
  are listed as contributors and copyright holders in DESCRIPTION.
* All examples run without `\dontrun{}`. The example that writes a pdf file
  writes to `tempfile()`.
