context("test readtext methods")

test_that("test print.readtext", {
    expect_that(
        print(readtext("../data/fox/fox.txt")),
        prints_text("readtext object consisting of 1 document and 0 docvars.")
    )
    
    testreadtext <- readtext(
        c(
            "../data/fruits/apple.txt",
            "../data/fruits/orange.txt"
        )
    )
    expect_that(
        print(testreadtext),
        prints_text("readtext object consisting of 2 documents and 0 docvars.")
    )
    
    expect_output(
        print(readtext("../data/csv/test.csv", text_field = "text")),
        "readtext object consisting of 2 documents and 2 docvars."
    )
})


test_that("test as.character.readtext", {
    tmp <- readtext("../data/csv/test.csv", text_field = "text")
    expect_equal(
        as.character(tmp),
        c(test.csv.1 = "Lorem ipsum.", test.csv.2 = "Dolor sit")
    )
})

test_that("print.readtext shows a table without tibble being loaded (#177)", {
    out <- capture.output(print(readtext("../data/fox/fox.txt")))
    expect_false(any(grepl("$text", out, fixed = TRUE)))
    expect_false(any(grepl("trunc_mat", out, fixed = TRUE)))
    expect_true(any(grepl("fox.txt", out, fixed = TRUE)))

    # tibble supplies a print method for the "trunc_mat" class, so check that
    # the method used is the one defined in this package
    x <- readtext:::trunc_mat_tibble(readtext("../data/fox/fox.txt"))
    expect_s3_class(x, "trunc_mat_tibble")
})
