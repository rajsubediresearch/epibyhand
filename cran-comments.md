## Test environments

* Local: macOS 27 (Apple silicon), R 4.6.1
* GitHub Actions: ubuntu-latest (R devel, release, oldrel-1), windows-latest
  (R release), macos-latest (R release)
* win-builder: R-devel

## R CMD check results

0 errors | 0 warnings | 0 notes

## Notes

This is an update. It adds incidence rates from person-time, the
Mantel-Haenszel rate ratio, direct and indirect standardization, and years of
potential life lost, with a second vignette, as described in NEWS.md. Existing
functions are unchanged apart from a wording fix in one printed note and
clearer errors when person-time data are passed to functions for counts.

The package still imports only stats.

There are no reverse dependencies.

The spell check flags author surnames (Haenszel, Breslow, Garwood) and an
organisation acronym (IARC) in the DESCRIPTION references. All are correct as
written.
