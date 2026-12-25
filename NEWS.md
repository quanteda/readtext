readtext (development version)
==============================
* Fixed an error, "argument is of length zero", when reading an archive with an upper-case extension, such as `.ZIP`, `.TAR` or `.tar.GZ`. URLs that end in an upper-case extension, such as `.CSV`, are no longer rejected.
* Nested objects in `.json` files now give one docvar per key, such as `user.name` and `user.id` for the object `user`. The docvar `user` held deparsed R code, or the documents were repeated for every key. For these files, `docid_field = "user"` no longer works and needs the full name, such as `"user.id"`. In files with one object per line, an array such as `"tags": ["p", "q"]` is now one docvar and no longer repeats the document (#196).
* The `text` column is now always character. Texts that look like numbers in delimited, `.json`, `.xml`, Excel and `.ods` files were converted before, so `007` became `7` and `1.50` became `1.5`. In delimited and `.json` files, an empty text in a column that otherwise looks numeric is now `""`. It was `NA`. The literal text `"NA"` in a `.json` file now stays as text. Numbers in the text field of Excel, `.ods` and `.json` files are written in full, such as `"100000"` (#198).
* Arguments in `...` that were ignored for Excel and `.ods` files, such as `sheet`, `skip`, `n_max` and `range`, now take effect. They are passed to `readxl::read_excel()` and `readODS::read_ods()`. All sheets are read unless `sheet` is given or `range` names a sheet. This requires **readODS** 2.2.0 or later (#197).
* Headings in `.odt` files are now read. Tabs and line breaks in `.docx` and `.odt` files, repeated spaces in `.odt` files, and non-breaking hyphens in `.docx` files are now kept. Words separated only by a tab or a line break were joined (#195).

readtext v0.93
==============
* Fixed a bug in how `doc_id` values are made unique when the same identifiers occur in several files, which could produce duplicated `doc_id` values depending on the number of files and the depth of their path. Some `doc_id` values that were already unique also change, because the filename is no longer added when directory names are enough to distinguish the files: for example, `d1/f.csv/f.csv.1` becomes `d1/f.csv.1`.
* Fixed an error when the same identifiers occur in files at different directory depths (#184).
* Fixed `docid_field` being ignored for files containing a single document, such as a `.csv` file with one row (#160, thanks to @M-Colley).
* Reading `.docx` and `.odt` files, or `.zip` and `.tar` archives, no longer leaves their extracted contents in the temporary directory (#180, thanks to @gcpoole).
* Added a `sep` argument to `readtext()` for specifying the field separator of `.csv`, `.tsv`, and `.tab` files, such as `sep = ";"` for semicolon-delimited `.csv` files (#170, thanks to @chainsawriot).
* Fixed the encodings being applied to the wrong files when `encoding` has one value for each file, and the files are not specified in sorted order.
* Files whose names contain characters used in glob patterns, such as `test[1].txt`, can now be read (#169).
* The error for a file that does not exist now names the file (#173).
* Fixed the printing of readtext objects when the **tibble** package is not loaded (#177).
* Fixed an error when reading `.zip` files created on macOS that include a `__MACOSX` folder (#89).
* Fixed `.csv`, `.tsv`, and `.tab` files not being converted from the encoding specified in `encoding`, which caused an error for most encodings other than UTF-8 and Latin-1.
* `readtext()` now warns when texts are not valid UTF-8, naming the files affected (#108).
* Fixed text being lost after the first invalid character when reading a `.txt` file using `encoding = "UTF-8"`.
* RTF files with the extension `.doc` can now be read (#164).
* Fixed docvars from filenames or file paths being assigned to the wrong documents, or causing an error, when files contain more than one document, such as rows of a `.csv` file (#9).

readtext v0.92.1
================
* First CRAN release since v0.91. There are no changes to the functions, only to the documentation and package metadata, including those listed for v0.92.
* Corrected the link to `data.table::fread()` in the documentation, as noted by CRAN.

readtext v0.92
==============
* Updated the link to `data.table::fread()` in the documentation (#179, thanks to @chainsawriot).
* Added the package website to `DESCRIPTION` (#176, thanks to @olivroy).
* Added spell checking of the documentation to the tests.
* This version was not released on CRAN.

readtext v0.91
==============
* Completes changes for compatibility with quanteda 4.0.

readtext v0.90
==============
* Removes the deprecated quanteda functions: `docvars()`, `docnames()`, `texts()`.

readtext v0.82
==============
* Moves some quanteda functions to this package: `docvars()`, `docnames()`, `texts()`
* Updates print method to use **pillar** instead of tibble
* Modernizes some of the **testthat** syntax.

readtext v0.81
==============
* Fixed a problem in the examples breaking CRAN checks on Solaris.
* Changed documentation to markdown.

readtext v0.80
==============
* Updated for compatibility with newer versions of the **readODS** and **pdftools** packages.
* ".DOCX" (with uppercase filename extensions) are now handled correctly.

readtext v0.76
==============
* Fixed a bug in the assignment function for document IDs that caused failure when reading a file with only a text_field and a specified docid_field.

readtext v0.75
==============
* Added docid_field argument for columnar data (#155).

readtext v0.74
==============

* Added support for RTF format (.rtf).


readtext v0.7.2
==============

* Added support for Open Document format (.odt).


readtext v0.7.2
==============

* Fixed #138, which caused single-column .csv-type files not to load correctly.


readtext v0.7.1
==============

*  Added `readtext_options()`, fixes #123.


readtext v0.7.0
==============

*  Move to **xml2** instead of the older **XML** package.  
*  Change options settings so that package can be used without loading it first.


readtext v0.5.0
==============

First CRAN release.
