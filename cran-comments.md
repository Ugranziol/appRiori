## Submission

This is an update of appRiori (0.0.6 -> 0.0.7). It fixes several bugs in the
Shiny app (customized contrasts with numeric level names, interaction design
matrices broken by the defunct `dplyr::group_by_()`, generated code for
three-way interactions), requires dplyr (>= 1.0.0), and adds a testthat test
suite that now runs during R CMD check. See NEWS.md for details.

## Test environments

* local Windows 11, R 4.6.1
* GitHub Actions: windows-latest (release), macos-latest (release),
  ubuntu-latest (devel, release, oldrel-1)
* win-builder (devel)

## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependencies

There are no reverse dependencies on CRAN.
