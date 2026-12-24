## Purpose

* Fixes bugs in how document identifiers, document variables, and encodings are assigned when reading multiple files.
* Adds a `sep` argument to `readtext()` for delimited files.
* Removes temporary files after reading archives and `.docx` and `.odt` files.

See NEWS.md for the full list of changes.

## Test environments

* local macOS 27.3, R 4.6.2
* GitHub Actions: macOS (release), Windows (release), Ubuntu (devel, release, oldrel-1)
* R-hub: Linux, Windows, and macOS arm64 (R-devel)

## R CMD check results

TODO: confirm after repeating the win-builder checks.

## Reverse dependencies

We checked 16 reverse dependencies using `revdepcheck::revdep_check()`, comparing R CMD check results across the CRAN and development versions of this package.

* We saw 0 new problems
* We failed to check 0 packages
