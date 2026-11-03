## Test environments

* Local: macOS 27 (Apple silicon), R 4.6.1
* GitHub Actions: ubuntu-latest (R devel, release, oldrel-1), windows-latest
  (R release), macos-latest (R release)
* win-builder: R-devel

## R CMD check results

0 errors | 0 warnings | 0 notes

## Notes

This is an update. It adds renderers that display derivations as typeset
mathematics in documents (`to_latex()`, `to_markdown()`, and a `knit_print()`
method), described in NEWS.md. No computation has changed.

knitr remains in Suggests: the `knit_print()` method is registered through
`S3method(knitr::knit_print, ...)` in the NAMESPACE, so it is only registered
when knitr is loaded.

There are no reverse dependencies.

The spell check flags author surnames (Haenszel, Breslow) and an organisation
acronym (IARC) in the DESCRIPTION references. All are correct as written.
