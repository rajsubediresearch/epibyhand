## Test environments

* Local: Windows 11, R 4.6.1
* GitHub Actions: ubuntu-latest (R devel, release, oldrel-1), windows-latest
  (R release), macos-latest (R release)
* win-builder: R-devel

## R CMD check results

0 errors | 0 warnings | 0 notes

## Notes

This is an update. It adds one function, `predictive_value()`, and fixes two
bugs described in NEWS.md.

There are no reverse dependencies.

The spell check flags author surnames (Haenszel, Breslow) and an organisation
acronym (IARC) in the DESCRIPTION references. All are correct as written.
