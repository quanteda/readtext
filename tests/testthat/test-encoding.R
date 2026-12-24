context("test encoding function")

test_that("test encoding function on simple text files", {
    skip_on_os("windows")
    skip_on_cran()
    cat("This is UTF-8 aęiíoõuü 日本語", file = (tempf <- tempfile(fileext = ".txt")))
    rt <- readtext(tempf)
    suppressMessages(enc <- encoding(rt, verbose = FALSE))
    expect_equal(
        enc,
        list(probably = "UTF-8", all = "UTF-8")
    )
    
    expect_equal(
        enc,
        list(probably = "UTF-8", all = "UTF-8")
    )
    
    expect_message(
        encoding(rt, verbose = FALSE),
        "Probable encoding: UTF-8"
    )
    
    expect_identical(
        Encoding(as.character(readtext(tempf, encoding = "UTF-8"))),
        "UTF-8"
    )
})

test_that("test encoding function on simple text files, Russian 8-bit encoding", {
    cat(iconv("Это предложение на русском языке.", from = "UTF-8", to = "KOI8-R"),
              file = (tempf <- tempfile(fileext = ".txt")))
    # this warns that the text is not valid UTF-8, if that is the native encoding
    rt <- readtext(tempf, verbosity = 0)
    enc <- encoding(rt, verbose = FALSE)
    expect_equal(
        enc,
        list(probably = "KOI8-R", all = "KOI8-R")
    )

    # converting
    rt <- readtext(tempf, encoding = "KOI8-R")
    enc <- encoding(rt, verbose = FALSE)
    expect_equal(
        enc,
        list(probably = "UTF-8", all = "UTF-8")
    )
})
