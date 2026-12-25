## Purpose

* Fixes bugs in how document identifiers, document variables, and encodings are assigned when reading multiple files.
* Fixes bugs in reading text columns, nested JSON, spreadsheets, and `.docx` and `.odt` files.
* Adds a `sep` argument to `readtext()` for delimited files.
* Removes temporary files after reading archives and `.docx` and `.odt` files.

See NEWS.md for the full list of changes.

## Test environments

* local macOS 27.3, R 4.6.2
* GitHub Actions: macOS (release), Windows (release), Ubuntu (devel, release, oldrel-1)
* R-hub: Linux, Windows, and macOS arm64 (R-devel)
* win-builder: Windows (devel, release, oldrelease)

## R CMD check results

0 errors | 0 warnings | 1 note

* win-builder reports a possibly invalid URL, https://www.un.org/en/about-us/universal-declaration-of-human-rights, with the status 403 (Forbidden). The URL is correct and opens in a browser, but the site refuses automated requests. It is unchanged from the version on CRAN.

## Reverse dependencies

We checked 16 reverse dependencies using `revdepcheck::revdep_check()`, comparing R CMD check results across the CRAN and development versions of this package.

* We saw 0 new problems
* We failed to check 0 packages
