# devtools::load_all('~/code/readtext/')
# options(error=traceback)

context("test filename extension case")

test_that("test case for txt files with glob", {
    expect_equal(
        length(as.character(readtext( '../data/TXTcaps/*.TXT'))),
        2
    )

    # Expect no warning
    expect_warning( readtext( '../data/TXTcaps/*.TXT'), NA)
})

test_that("test case for csv files with glob", {
    expect_equal(
        length(as.character(readtext(
            '../data/CSVcaps/*.CSV', text_field='text'
        ))),
        4
    )
    # Expect no warning
    expect_warning( readtext( '../data/CSVcaps/*.CSV'), NA)
})

test_that("archives with an upper-case extension are unpacked", {
    zip_file <- normalizePath(test_path("../data/zip/inauguralTopLevel.zip"))
    dir <- tempfile()
    dir.create(dir)
    old <- setwd(dir)
    on.exit({
        setwd(old)
        unlink(dir, recursive = TRUE)
    })
    writeLines("hello", "a.txt")
    utils::tar("a.TAR", "a.txt")
    utils::tar("a.tar.GZ", "a.txt", compression = "gzip")
    for (file in c("a.TAR", "a.tar.GZ"))
        expect_equal(readtext(file)$text, "hello")
    file.copy(zip_file, "b.ZIP")
    expect_equal(readtext("b.ZIP")$text, readtext(zip_file)$text)
})

test_that("URLs with an upper-case extension are accepted", {
    local_mocked_bindings(cache_remote = function(url, ...) "local-file")
    expect_equal(readtext:::download_remote("https://example.org/a.CSV", FALSE, FALSE),
                 "local-file")
})
