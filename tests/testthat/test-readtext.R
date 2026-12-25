# TODO: re-do docs
# TODO: Check and remove extranous codes # TODO: recurse file listing for e.g. remote ZIP file
# TODO: readtext with csv doesn"t seem to require text_field

dvars <- function(x) as.data.frame(x)[, -c(1:2)]

test_that("test readtext with single filename", {
    fox <- c(fox.txt = "The quick brown fox jumps over the lazy dog.")
    expect_equal(
        as.character(readtext("../data/fox/fox.txt")),
        fox
    )
})

test_that("test for deprecated warning for text()", {
    fox <- c(fox.txt = "The quick brown fox jumps over the lazy dog.")
    expect_warning(
        texts(readtext("../data/fox/fox.txt")),
        "'texts.readtext' is deprecated.
Use 'Use as.character() instead' instead.",
        fixed = TRUE
    )
})

test_that("test readtext with vector of filenames", {
    expect_equal(
        length(as.character(readtext(
            c(
                "../data/fruits/apple.txt",
                "../data/fruits/orange.txt"
            )
        ))),
        2
    )
})

test_that("test readtext with glob-style mask", {
    expect_equal(
        length(as.character(readtext(
            "../data/glob/*.txt"
        ))),
        5
    )

    expect_equal(
        length(as.character(readtext(
            "../data/glob/?.txt"
        ))),
        4
    )

    # Glob in non-last part of filename
    expect_equal(
        length(as.character(readtext(
            "../data/glob/*/test.txt"
        ))),
        2
    )

    # It would be nice to be able to test that escaped glob doesn"t special
    # characters in filename, but R check won"t allow a file of this name to
    # exist in the package... This should still pass if run the test manually
    # (having created the file, supposing your platform supports it)
    #  expect_equal(
    #      length(as.character(readtext(
    #              "../data/glob/special/\\*.txt"
    #      ))),
    #      1
    #  )
})

test_that("test structured readtext with glob-style mask", {
    expect_equal(
        nrow(readtext("../data/csv/test*.csv", text_field = "text")),
        6
    )
    expect_equal(
        nrow(readtext("../data/csv/test*.csv", text_field = "text")),
        6
    )
})


test_that("test remote text file", {
    skip_on_cran()
    expect_equal(
        as.character(readtext("https://raw.githubusercontent.com/quanteda/readtext/main/tests/data/fox/fox.txt")),
        c(fox.txt = "The quick brown fox jumps over the lazy dog.")
    )
    # ignore_missing_files with an existing file should make no difference
    expect_equal(
        as.character(readtext("https://raw.githubusercontent.com/quanteda/readtext/main/tests/data/fox/fox.txt",
                       ignore_missing_files = TRUE)),
        c(fox.txt = "The quick brown fox jumps over the lazy dog.")
    )
    
    # ingores parameters in URL
    expect_equal(
        as.character(readtext("https://raw.githubusercontent.com/quanteda/readtext/main/tests/data/fox/fox.txt?x=1&y=2",
                       ignore_missing_files = TRUE)),
        c(fox.txt = "The quick brown fox jumps over the lazy dog.")
    )

    
})


test_that("test remote csv file", {
    skip_on_cran()
    expect_equal(
        as.character(readtext("https://raw.githubusercontent.com/quanteda/readtext/main/tests/data/csv/test.csv", text_field = "text")),
        c(test.csv.1 = "Lorem ipsum.", test.csv.2 = "Dolor sit")
    )
})


context("test that require recursive invocation of listFileNames (i.e. because a special filename resolves to another special filename)")

test_that("test zip file", {
    skip_on_cran()
    skip_on_os("windows")
    DATA_DIR <- system.file("extdata/", package = "readtext")
    # these files are in different encodings, which can cause a warning
    rt <- suppressWarnings(readtext(paste0(DATA_DIR, "/data_files_encodedtexts.zip")))
    expect_equal(length(as.character(rt)), 36)
})

test_that("test warning for unrecognized filetype", {
    expect_warning(
        readtext("../data/empty/empty.nonesuch"),
        paste0("Unsupported extension ", sQuote("nonesuch"), " of file *")
    )

    # But test that it still loads
    expect_warning(
        readtext("../data/unknown/unknown"),
        paste0("Unsupported extension ", sQuote(""), " of file *")
    )
    expect_equal(
        readtext("../data/unknown/unknown", verbosity = 0)$text,
        "The quick brown fox jumps over the lazy dog."
    )
})


# TODO: Refactor this to loop over filetypes
test_that("test csv files", {
    # Test corpus object
    testcorpus <- readtext("../data/csv/test.csv", text_field = "text")
    expect_identical(
        as.data.frame(testcorpus)[, -c(1:2)],
        data.frame(list(colour = c("green", "red"), number = c(42L, 99L)))
    )
    expect_equal(
        as.character(testcorpus),
        c(test.csv.1 = "Lorem ipsum.", test.csv.2 = "Dolor sit")
    )

    expect_error(
        readtext("../data/csv/*", text_field = "nonesuch"),
        "There is no field called"
    )

    expect_error(
        readtext("../data/csv/*", text_field = 9000),
        "There is no 9000th field"
    )
})

test_that("test tab files", {
    testcorpus <- readtext("../data/tab/test.tab", text_field = "text")
    expect_equal(
        as.data.frame(testcorpus)[, -c(1:2)],
        data.frame(list(colour = c("green", "red"), number = c(42, 99)), 
                          stringsAsFactors = FALSE)
    )
    expect_equal(
        testcorpus$text,
        unname(c(test.tab.1 = "Lorem ipsum.", test.tab.2 = "Dolor sit"))
    )
    
    expect_error(
        readtext("../data/tab/test.tab", text_field = "nonexistent"),
                 "There is no field called nonexistent"
    )
    
})

test_that("test tsv files", {
    testcorpus <- readtext("../data/tsv/test.tsv", text_field = "text")
    expect_that(
        as.data.frame(testcorpus)[, -c(1:2)],
        equals(data.frame(list(colour = c("green", "red"), number = c(42, 99)), 
                          stringsAsFactors = FALSE))
    )
    expect_that(
        as.character(testcorpus),
        equals(c(test.tsv.1 = "Lorem ipsum.", test.tsv.2 = "Dolor sit"))
    )
    
    expect_error(
        readtext("../data/tsv/test.tsv", text_field = "nonexistant"),
                 "There is no field called nonexistant"
    )
    
})


test_that("test xml files", {
    # Test corpus object
    testcorpus <- readtext("../data/xml/test.xml", text_field = "text")
    expect_equal(
        data.frame(testcorpus[, -c(1, 2)]),
        data.frame(list(colour = c("green", "red"), number = c(42, 99)), 
                          stringsAsFactors = FALSE)
    )
    expect_equal(
        unname(as.character(testcorpus)),
        c("Lorem ipsum.", "Dolor sit")
    )
    expect_identical(
        testcorpus$doc_id,
        c("test.xml.1", "test.xml.2")
    )

    expect_warning(
        readtext("../data/xml/test.xml", text_field = 1),
        "You should specify text_field by name.*"
    )
    expect_identical(
        unname(as.character(suppressWarnings(readtext("../data/xml/test.xml", text_field = 1)))),
        c("Lorem ipsum.", "Dolor sit")
    )
    expect_identical(
        testcorpus$doc_id,
        c("test.xml.1", "test.xml.2")
    )
    
    expect_error(
        readtext("../data/xml/test.xml", text_field = "nonesuch"),
        "There is no field called"
    )
    
    expect_error(
        readtext("../data/xml/test.xml", text_field = 9000),
        "There is no 9000th field"
    )
})


test_that("docid_field is used for xml files", {
    path <- tempfile(fileext = ".xml")
    on.exit(unlink(path))
    writeLines(paste0("<docs><doc><text>one</text><id>a</id></doc>",
                      "<doc><text>two</text><id>b</id></doc></docs>"), path)
    result <- readtext(path, text_field = "text", docid_field = "id")
    expect_equal(result$doc_id, c("a", "b"))
    expect_equal(names(result), c("doc_id", "text"))
    expect_error(
        readtext(path, text_field = "text", docid_field = "nonesuch"),
        "There is no field called"
    )
})


test_that("test xml files with XPath", {

    expected <- c("The quick brown fox")
    names(expected) <- "tei.xml"

    actual <- readtext("../data/xml/tei.xml",
                      text_field = "/d1:TEI/d1:text/d1:body//d1:p")#,
                      # namespaces = c(tei = "https://www.tei-c.org/ns/1.0"))
    expect_equal(as.character(actual), expected)


    actual <- readtext("../data/xml/tei.xml", collapse = "P",
                       text_field = "/d1:TEI/d1:text/d1:body//d1:p")
                       # namespaces = c(tei = "https://www.tei-c.org/ns/1.0"))
    expect_equal(unname(as.character(actual)), "The Pquick Pbrown Pfox")

    actual <- readtext("../data/xml/tei.xml", collapse = "P",
                      text_field = "/d1:TEI//*/text()")#,
                      # namespaces = c(tei = "https://www.tei-c.org/ns/1.0"))
    expect_equal(unname(as.character(actual)), "Lorem Ipsum 1PSome PlacePAnywhere, USPNopePThe Pquick Pbrown PfoxPNope")

})


test_that("test readtext() with docvarsfrom = filenames", {
    
    expect_that(
        dvars(readtext("../data/docvars/one/*", docvarsfrom = "filenames")),
        equals(data.frame(list(docvar1 = c(1L, 2L), docvar2 = c("apple", "orange")), 
                          stringsAsFactors = FALSE))
    )
    
    expect_that(
        dvars(readtext("../data/docvars/dash/*", docvarsfrom = "filenames", dvsep = "-")),
        equals(data.frame(list(docvar1 = c(1,2), docvar2 = c("apple", "orange")), 
                          stringsAsFactors = FALSE))
    )
    
    
    expect_that(
        dvars(readtext("../data/docvars/two/*txt", docvarsfrom = "filenames")),
        equals(data.frame(list(docvar1 = c(1,2), docvar2 = c("apple", "orange")), docvar3 = c("red", "orange"), 
                          stringsAsFactors = FALSE))
    )
    
    expect_error(
        readtext("../data/docvars/two/*json", text_field = "nonesuch", docvarsfrom = "filenames"),
                "There is no field called"
    )
    
    expect_error(
        readtext("../data/docvars/unequal/*", docvarsfrom = "filenames"),
        "Filename elements are not equal in length."
    )
    
    expect_that(
        dvars(readtext("../data/docvars/two/*txt", docvarsfrom = "filenames",
                         docvarnames = c("id", "fruit", "colour"))),
        equals(data.frame(list(id = c(1,2), fruit = c("apple", "orange")), 
                          colour = c("red", "orange"), stringsAsFactors = FALSE))
    )

    expect_warning(
        dvars(readtext("../data/docvars/two/*txt", docvarsfrom = "filenames",
                         docvarnames = c("id", "fruit")
        )),
        "Fewer docnames supplied than existing docvars - last 1 docvar given generic names."
    )
    expect_that(
        dvars(suppressWarnings(readtext("../data/docvars/two/*txt", docvarsfrom = "filenames",
                         docvarnames = c("id", "fruit")))),
        equals(data.frame(list(id = c(1,2), fruit = c("apple", "orange")), 
                          docvar3 = c("red", "orange"), stringsAsFactors = FALSE))
    )
    
    expect_warning(
        dvars(readtext("../data/docvars/two/*txt", docvarsfrom = "filenames",
                         docvarnames = c("id")
        )),
        "Fewer docnames supplied than existing docvars - last 2 docvars given generic names."
    )
    
    #TODO: What happens if you supply more docnames?
    
    expect_error(
        dvars(readtext("../data/docvars/two/*txt", docvarsfrom = "nonesuch"))
    )
    
    #  Docvars from both metadata and filename
    expect_equal(
        dvars(readtext("../data/docvars/csv/*", docvarsfrom = c("filenames"), docvarnames = c("id", "fruit"), text_field = "text")),
        data.frame(list(shape = c("round", NA), texture = c(NA, "rough"), id = c(1, 2), fruit = c("apple", "orange")), 
                   stringsAsFactors = FALSE)
    )
    
    # #  Docvars from both metadata and filename
    # expect_equal(
    #     dvars(readtext("../data/docvars/json/*", docvarsfrom = c("filenames", "metadata"), docvarnames = c("id", "fruit"), text_field = "text")),
    #     data.frame(list(id = c(1, 2), fruit = c("apple", "orange"), shape = c("round", NA), texture = c(NA, "rough")), stringsAsFactors = FALSE)
    # )
    
})

test_that("test docvars.readtext warning with field != NULL", {
    expect_identical(
        dvars(readtext("../data/fox/fox.txt")),
        data.frame(x = 1)[, 0, drop=FALSE]
    )
})

test_that("test that readtext encoding argument must be either length 1 or same length as the number of files", {
    expect_error(
        readtext(
            c("../data/fox/fox.txt", "../data/fox/fox.txt", "../data/fox/fox.txt", "../data/fox/fox.txt"),
            encoding = c("utf-8", "utf-8")
        ),
        "Encoding parameter must be length 1, or as long as the number of files"
    )
})

context("Loading a corpus from a zip archive")
test_that("A single-level zip file containing txt files can be loaded",{
    qc <- readtext("../data/zip/inauguralTopLevel.zip")
    expect_equal(nrow(qc), 57)
})




context("Loading an empty gzipped tar archive")
test_that("An empty tar.gz file raises an error",{
    expect_error(
        readtext("../data/empty/test.tar.gz"),
        "File '../data/empty/test.tar.gz' does not exist"
    )
})


test_that("test reading structured text files with different columns", {
    testcorpus <- readtext(
        "../data/fruits/*.csv",
        text_field = "text"
    )
    
    expect_equal(
        dvars(testcorpus),
        data.frame(list(
            color = c("green", "orange", NA, NA), 
            shape = c(NA, NA, "round", "long")
        ),
        stringsAsFactors = FALSE)
    )
    expected_texts <- c("apple", "orange", "apple", "banana")
    names(expected_texts) <- c("1.csv.1", "1.csv.2", "2.csv.1", "2.csv.2")
    expect_equal(
        as.character(testcorpus),
        expected_texts
    )
})




context("Tests of new readtext internals. If these fail, it doesn't necessarily affect the exposed API")

context("Tests for list_files")

test_that("Test function to list files", {
    
    expect_error(
        readtext:::list_files("nonesuch://example.org/test.txt"),
        "Unsupported URL scheme"
    )
    
    testExistingFile <- readtext:::get_temp()
    file.create(testExistingFile)
    expect_equal(readtext:::list_files(testExistingFile), 
                 testExistingFile)
    expect_equal(readtext:::list_files(paste0('file://', testExistingFile)), 
                 testExistingFile)
    
    
    # Test vector of filenames
    testExistingFile2 <- readtext:::get_temp()
    file.create(testExistingFile2)
    expect_equal(
        readtext:::list_files(c(testExistingFile, testExistingFile2)),
        sort(c(testExistingFile, testExistingFile2))
    )
    
    # TODO: Test vector of filename and URL
    expect_equal(
        readtext:::list_files(c(testExistingFile, testExistingFile2)),
        sort(c(testExistingFile, testExistingFile2))
    )
    
    file.remove(testExistingFile)
    expect_error(
        readtext:::list_files(testExistingFile),
        paste0("File '", testExistingFile, "' does not exist"), fixed = TRUE
    )
    expect_equal(
        readtext:::list_files(testExistingFile, ignore_missing = TRUE),
        character(0)
    )
    
    
    #Test globbing
    tempdir <- readtext:::get_temp(directory = TRUE)
    
    file.create(file.path(tempdir, "1.tsv"))
    file.create(file.path(tempdir, "2.tsv"))
    file.create(file.path(tempdir, "10.tsv"))
    
    expect_equal(
        length(readtext:::list_files(paste0(tempdir, "/", "*.tsv" ))),
        3
    )
    
    expect_equal(
        length(readtext:::list_files(paste0(tempdir, "/", "?.tsv" ))),
        2
    )
    
    expect_error(
        length(readtext:::list_files(paste0(tempdir, "/", "?.txt" ))),
        paste0("File '", tempdir, "/?.txt' does not exist"), fixed = TRUE
    )
    
    
    # Test globbing subdir
    
    tempsubdir1 <- readtext:::get_temp(temp_dir = tempdir, directory = TRUE)
    tempsubdir2 <- readtext:::get_temp(temp_dir = tempdir, directory = TRUE)
    
    file.create(file.path(tempsubdir1, "1.tsv"))
    file.create(file.path(tempsubdir1, "2.tsv"))
    file.create(file.path(tempsubdir2, "1.tsv"))
    
    expect_equal(
        length(readtext:::list_files(paste0(tempdir, "/", "*/", "?.tsv" ))),
        3
    )
    
    
    expect_error(
        readtext:::list_files("http://example.org/test.nonesuch"),
        "Remote URL does not end in known extension."
    )
    
})
    
test_that("Test function to list files with remote sources", {
    skip_on_cran()
    expect_error(
      readtext:::list_files("https://www.google.com/404.txt"),
      ".*404.*"
    )
    
    expect_equal(
      dim(readtext("https://www.google.com/404.txt", ignore_missing_files = TRUE)),
      c(1,2)
    )
})


test_that("text vectors have names of the files they come from by default (bug 221)", {

        expect_equal(
            names(as.character(readtext("../data/fox/fox.txt"))),
            "fox.txt"
        )

        actual_names <- names(as.character(readtext(
            "../data/csv/test*.csv", text_field = "text"
        )))
        expect_true(
            setequal(
                c("test.csv.1", "test.csv.2", "test2.csv.1", "test2.csv.2", "test3.csv.1", "test3.csv.2"),
                actual_names
            )
        )

        actual_names <- names(as.character(readtext(
            "../data/glob/*.txt"
        )))
        expect_true(
            setequal(
                c("1.txt", "2.txt", "3.txt", "4.txt", "10.txt"),
                actual_names
            )
        )

        actual_names <- names(as.character(readtext(
            "../data/tar/test.tar"
        )))
        expect_true(
            setequal(
                c("test.txt", "test2.txt", "test3.txt", "test4.txt"),
                actual_names
            )
        )

}) 

test_that("test globbed tar file",{
    skip_on_cran()
    skip_on_os("linux")
    expect_equal(
        unname(as.character(readtext("../data/tar/*"))),
        c("Lorem ipsum", "brown fox", "Dolor sit", "The quick")
    )
})

test_that("test html file",{
    expected <- c("The quick brown fox \njumps over the lazy dog")
    names(expected) <- "html5.html"

    expect_equal(
        as.character(readtext("../data/html/html5.html")),
        expected
    )

})

test_that("test malformed html file",{
    skip_on_os("windows")
    expected <- c("The quick brown fox \n    \njumps over the lazy dog")
    names(expected) <- "malformed_html5.html"
    expect_equal(
        as.character(readtext("../data/html/malformed_html5.html")),
        expected
    )
})

test_that("test for pdf file", {
    skip_on_os("windows")
    expect_output(
        cat(as.character(readtext("../data/pdf/test.pdf"))),
        "The quick brown fox jumps over the lazy dog\n" 
    )
})

test_that("test for odt file", {
	expected <- c("The quick brown fox jumps over the lazy dog")
	names(expected) <- "test.odt"
	expect_equal(
		as.character(readtext("../data/odt/test.odt")),
		expected
	)
	
})

test_that("test for docx file", {
    expected <- c("The quick brown fox jumps over the lazy dog")
    names(expected) <- "test.docx"
    
    expect_equal(
        as.character(readtext("../data/docx/test.docx")),
        expected
    )
})

test_that("docx and odt files keep headings, tabs, line breaks, spaces and hyphens", {
    expect_identical(
        unname(as.character(readtext("../data/docx/tabs_breaks.docx"))),
        "Name\tAge\nAnn\nLee-Su"
    )
    expect_identical(
        unname(as.character(readtext("../data/odt/tabs_breaks.odt"))),
        "People\nName\tAge\nAnn Bo   Lee"
    )
})

test_that("test for doc file", {
    skip_on_os("windows")  
    expected <- paste(rep(c("The quick brown fox jumps over the lazy dog."), 10), collapse = " ")
    names(expected) <- "test.doc"

    txts <- as.character(readtext("../data/doc/test.doc"))
    namestmp <- names(txts)
    txts <- stringi::stri_replace_all_regex(txts, "\\n", " ")
    names(txts) <- namestmp

    expect_equal(
        txts,
        expected
    )
})

test_that("test json files", {
    skip_on_cran()
    skip_on_os("linux")
    expect_equal(
        unname(as.character(readtext("../data/json/test*json", text_field = "text"))),
        c("Lorem ipsum", "Dolor sit", "The quick", "brown fox", "Now is the winter")
    )
    
    #  test.json and test2.json are newline-delimited json
    #  test3.json is a single json object
    expected_docvars <- data.frame(list(
        colour = c("green", "red", "orange", "blue", NA), 
        number = c(42, 99, 0, NA, 3)),
        stringsAsFactors = FALSE)
    expected_docvars <- expected_docvars[order(expected_docvars$number),]
    row.names(expected_docvars) <- NULL
    actual_docvars <- dvars(readtext("../data/json/test*json", text_field = "text"))
    actual_docvars <- actual_docvars[order(actual_docvars$number),]
    row.names(actual_docvars) <- NULL
    row.names(actual_docvars)
    row.names(expected_docvars)
    expect_equal(
        actual_docvars,
        expected_docvars
    )
    
    expect_error(
        readtext("../data/json/test*json", text_field = 1),
        "Cannot use numeric text_field with json file"
    )
    
    expect_error(
        readtext("../data/json/test3.json", text_field = "nonesuch"),
        "There is no field called nonesuch in file"
    )
    
    
    # Twitter json files
    tweetSource <- readtext("../data/tweets/stream.json", source = "twitter")
    
    expect_equal(
        as.character(tweetSource),
        c(stream.json.1 = "I jumped over the lazy @dog", stream.json.2 = "Yawn")
    )
    
    expect_equal(
        dvars(tweetSource)$statuses_count,
        c(16204, 200)
    )
    
    expect_equal(
        dvars(tweetSource)$screen_name,
        c("foxxy", "dog")
    )
    
    
})

test_that("nested objects in JSON files become separate docvars", {
    f <- tempfile(fileext = ".json")
    on.exit(unlink(f))
    objects <- c('{"text": "a", "user": {"name": "Ann", "geo": {"lat": 1.5, "lon": 2}}}',
                 '{"text": "b", "user": {"name": "Bo", "geo": {"lat": 3.5, "lon": 4}}}')
    expected <- data.frame(text = c("a", "b"), user.name = c("Ann", "Bo"),
                           user.geo.lat = c(1.5, 3.5), user.geo.lon = c(2L, 4L),
                           stringsAsFactors = FALSE)
    read_json <- function(lines) {
        writeLines(lines, f)
        as.data.frame(suppressMessages(readtext(f, text_field = "text")))[, -1]
    }

    # one object per line, an array, and a single object on several lines
    expect_identical(read_json(objects), expected)
    expect_identical(read_json(c("[", objects[1], ",", objects[2], "]")), expected)
    expect_identical(read_json(gsub(", ", ",\n", objects[1])), expected[1, ])
})

test_that("JSON files with one object per line keep arrays and null values", {
    f <- tempfile(fileext = ".json")
    on.exit(unlink(f))
    read_json <- function(lines) {
        writeLines(lines, f)
        as.data.frame(suppressMessages(readtext(f, text_field = "text")))[-1]
    }
    objects <- list(
        c('{"text": "a", "user": {"tags": ["p", "q"]}}', '{"text": "b", "user": {"tags": ["r", "s"]}}'),
        c('{"text": "a", "user": {"x": [1, 2], "y": [1, 2, 3]}}', '{"text": "b", "user": {"x": [3], "y": []}}'),
        c('{"text": "a", "tags": ["p", "q"]}', '{"text": "b", "tags": ["r"]}'),
        c('{"text": "a", "user": {"name": "Ann"}}', '{"text": "b", "user": null}'),
        c('{"text": "a", "note": null}', '{"text": "b", "note": null}')
    )
    fields <- list("user.tags", c("user.x", "user.y"), "tags", "user.name", "note")
    for (i in seq_along(objects)) {
        expect_warning(result <- read_json(objects[[i]]), NA)
        expect_identical(result$text, c("a", "b"))
        expect_identical(names(result), c("text", fields[[i]]))
    }
    expect_identical(read_json(objects[[3]])$tags, c('c("p", "q")', "r"))
    expect_identical(read_json(objects[[4]])$user.name, c("Ann", NA))

    # every element of an array in the text field is a document
    expect_identical(read_json(c('{"text": ["a", "b"], "id": [1, 2], "n": 1}', '{"text": "c", "id": 3, "n": 2}')),
                     data.frame(text = c("a", "b", "c"), id = 1:3, n = c(1L, 1L, 2L), stringsAsFactors = FALSE))
    # a line can hold an array of objects
    expect_identical(read_json(c('[{"text": "a"}, {"text": "b"}]', '[{"text": "c"}]'))$text, c("a", "b", "c"))
})

if (.Platform$OS.type == "unix") {
    test_that("test readtext with folder", {
        expect_equal(
            length(readtext("../data/fruits")$text),
            7
        )
    })
}    



context("Loading a corpus from a tar archive")
test_that("A single-level tar file containing txt files can be loaded",{
    skip_on_cran()
    skip_on_os("linux")
    expect_equal(
        unname(as.character(readtext("../data/tar/test.tar"))),
        c("Lorem ipsum", "brown fox", "Dolor sit", "The quick")
    )
})

context("Loading a corpus from a gzipped tar archive")
test_that("A single-level tar.gz file containing txt files can be loaded",{
    skip_on_cran()
    skip_on_os("linux")
    expect_equal(
        unname(as.character(readtext("../data/targz/test.tar.gz"))),
        c("Lorem ipsum", "brown fox", "Dolor sit", "The quick")
    )
})

context("Loading a corpus from a bzipped tar archive")
test_that("A single-level tar.bz file containing txt files can be loaded",{
    skip_on_cran()
    skip_on_os("linux")
    skip_on_os("windows")
    expect_equal(
        unname(as.character(readtext("../data/tarbz/test.tar.bz"))),
        c("Lorem ipsum", "brown fox", "Dolor sit", "The quick")
    )
})

context("Tests for verbosity argument")
test_that("test warning for unrecognized filetype", {
       expect_warning(
           readtext("../data/empty/empty.nonesuch"),
           paste0("Unsupported extension ", sQuote("nonesuch"), " of file")
       )
       expect_warning(
           readtext("../data/empty/empty.nonesuch", verbosity = 3),
           paste0("Unsupported extension ", sQuote("nonesuch"), " of file")
       )
       expect_warning(
           readtext("../data/empty/empty.nonesuch", verbosity = 2),
           paste0("Unsupported extension ", sQuote("nonesuch"), " of file")
       )
       expect_warning(
           readtext("../data/empty/empty.nonesuch", verbosity = 1),
           paste0("Unsupported extension ", sQuote("nonesuch"), " of file")
       )
       expect_silent(
           readtext("../data/empty/empty.nonesuch", verbosity = 0)
       )
})

test_that("messages from list_file",{
    expect_silent(
        readtext("../data/zip/inauguralTopLevel.zip", verbosity = 0)
    )
    expect_silent(
        readtext("../data/zip/inauguralTopLevel.zip", verbosity = 1)
    )
    expect_message(
        readtext("../data/zip/inauguralTopLevel.zip", verbosity = 2),
        "Reading texts from \\.\\./data/zip/inauguralTopLevel\\.zip"
    )
    expect_message(
        readtext("../data/zip/inauguralTopLevel.zip", verbosity = 3),
        "reading \\(txt\\) file: .*1789-Washington\\.txt"
    )
})

test_that("readtext called with textfield works with deprecation warning", {
    expect_equal(
        nrow(readtext("../data/csv/test*.csv", text_field = "text")),
        6
    )
    expect_equal(
        nrow(dvars(readtext("../data/csv/test*.csv", text_field = "text"))),
        6
    )
    expect_equal(
        length(as.character(readtext("../data/csv/test*.csv", text_field = "text"))),
        6
    )
    expect_warning(
        readtext("../data/csv/test*.csv", textfield = "text"),
        "textfield is deprecated; use text_field instead"
    )
})


test_that("tests for Excel files", {

    expect_equal(unname(as.character(
        readtext("../data/xls/test.xlsx", text_field = "text"))),
        c("The quick", "brown fox", "jumps over", "the lazy dog.")
    )
    expect_that(
        dvars(readtext("../data/xls/test.xlsx", text_field = "text")),
        equals(data.frame(list(
                        colour = c("orange", "blue", "pink", "pink"),
                        number = c(0, NA, NA, NA),
                        taste = c(NA, NA, "sweet", "umami")
                        ), stringsAsFactors = FALSE))
    )


    expect_equal(
        as.character(readtext("../data/xls/test.xls", text_field = "text")),
        c("test.xls.1" = "The quick", "test.xls.2" = "brown fox", 
          "test.xls.3" = "jumps over", "test.xls.4" = "the lazy dog.")
    )
    expect_that(
        dvars(readtext("../data/xls/test.xls", text_field = "text")),
        equals(data.frame(list(
                        colour = c("orange", "blue", "pink", "pink"),
                        number = c(0, NA, NA, NA),
                        taste = c(NA, NA, "sweet", "umami")
                        ), stringsAsFactors = FALSE))
    )


})

test_that("tests for ODS files", {
    expect_equal(unname(as.character(
        readtext("../data/ods/test.ods", text_field = "text"))),
        c("The quick", "brown fox", "jumps over", "the lazy dog.")
    )
    expect_identical(
        readtext("../data/ods/test.ods", text_field = "text"),
        structure(list(doc_id = c("test.ods.1", "test.ods.2", "test.ods.3", 
                                  "test.ods.4"), text = c("The quick", "brown fox", "jumps over", 
                                                          "the lazy dog."), colour = c("orange", "blue", "pink", "pink"
                                                          ), number = c(0L, NA, NA, NA), taste = c(NA, NA, "sweet", "umami"
                                                          )), row.names = c(NA, -4L), class = c("readtext", "data.frame"
                                                          ))
    )

})

test_that("additional arguments reach the spreadsheet readers", {
    read_texts <- function(file, ...) {
        unname(as.character(readtext(file, text_field = "text", ...)))
    }
    for (f in c("../data/xls/test.xlsx", "../data/xls/test.xls", "../data/ods/test.ods")) {
        # each file has two sheets with two documents
        expect_identical(read_texts(f, n_max = 1), c("The quick", "jumps over"))
        expect_identical(read_texts(f, range = "A1:D2"), c("The quick", "jumps over"))
        expect_identical(read_texts(f, sheet = 2), c("jumps over", "the lazy dog."))
        expect_identical(read_texts(f, sheet = NULL), read_texts(f))
        # a sheet named in the range is read once
        for (range in list("Sheet2!A1:D2", cellranger::as.cell_limits("Sheet2!A1:D2")))
            expect_identical(read_texts(f, range = range), "jumps over")
        # arguments for another file type in the same call are ignored
        expect_identical(read_texts(c("../data/csv/test.csv", f), nrows = 1),
                         c("Lorem ipsum.", "The quick", "brown fox", "jumps over", "the lazy dog."))
    }
})


test_that("rases error when source is not valid", {
    
    expect_error(
        readtext('../data/nexis/sun_2000-11-01_0001.html', source = 1),
        'source must be a character'
    )
    expect_error(
        readtext('../data/nexis/sun_2000-11-01_0001.html', source = 'something'),
        "'nexis' is the only source type available for HTML."
    )
    expect_silent(
        readtext('../data/nexis/sun_2000-11-01_0001.html', source = 'nexis')
    )
    
    expect_error(
        readtext('../data/tweets/stream.json', source = 1),
        'source must be a character'
    )
    
    expect_error(
        readtext('../data/tweets/stream.json', source = 'something'),
        "'twitter' is the only source type available for json"
    )
    
    expect_silent(
        readtext('../data/tweets/stream.json', source = 'twitter')
    )
    
})

test_that("readtext works with one-column csv files (#138)", {
    expect_equivalent(
        readtext("../data/csv/data_onecol.csv"),
        data.frame(doc_id = paste("data_onecol.csv", 1:2, sep = "."),
                   text = c("foo foo foo foo", "bar bar bar bar"),
                   stringsAsFactors = FALSE)
    )
    expect_equivalent(
        readtext("../data/csv/data_twocol.csv"),
        data.frame(doc_id = paste("data_twocol.csv", 1:2, sep = "."),
                   text = c("foo foo foo foo", "bar bar bar bar"),
                   y = 1:2,
                   stringsAsFactors = FALSE)
    )
    expect_equivalent(
        readtext("../data/csv/data_twocol.csv", text_field = "x", docid_field = "y"),
        data.frame(doc_id = c("1", "2"),
                   text = c("foo foo foo foo", "bar bar bar bar"),
                   stringsAsFactors = FALSE)
    )
})

test_that("the text field is not converted to another type", {
    texts <- c("007", "1.50", "")
    f_csv <- tempfile(fileext = ".csv")
    f_json <- tempfile(fileext = ".json")
    on.exit(unlink(c(f_csv, f_json)))
    writeLines(c("n,text", paste(1:3, texts, sep = ",")), f_csv)
    writeLines(sprintf('{"n": "%d", "text": "%s"}', 1:3, texts), f_json)

    for (f in c(f_csv, f_json)) {
        rt <- suppressMessages(readtext(f, text_field = "text"))
        expect_identical(rt$text, texts)
        # docvars still get a type
        expect_identical(rt$n, 1:3)
    }
    expect_identical(readtext(f_csv, text_field = 2)$text, texts)
    expect_identical(readtext(f_csv, text_field = "text", colClasses = c(n = "character"))$text, texts)

    # the literal text "NA" is not a missing value
    writeLines('[{"text": "NA"}, {"text": "7"}]', f_json)
    expect_identical(suppressMessages(readtext(f_json, text_field = "text"))$text, c("NA", "7"))
})

test_that("numbers in the text field are written in full", {
    f_json <- tempfile(fileext = ".json")
    f_ods <- tempfile(fileext = ".ods")
    on.exit(unlink(c(f_json, f_ods)))
    writeLines('[{"text": 100000}, {"text": 1.5}, {"text": 0.00001}, {"text": null}]', f_json)
    readODS::write_ods(data.frame(text = c(100000, 1.5, 0.00001, NA), n = 1:4), f_ods)

    for (f in c(f_json, f_ods)) {
        rt <- suppressMessages(readtext(f, text_field = "text"))
        expect_identical(rt$text, c("100000", "1.5", "0.00001", NA))
    }
})

test_that("tests for ODS files", {
    expect_identical(
        unname(as.character(readtext("../data/rtf/*.rtf"))),
        c("The quick brown fox jumps over the lazy dog",
          "This is an example of “rich text” format.")
    )
})

test_that("doc_id is unique when the same ids occur in several files", {
    tmp_dir <- tempfile()
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
    # tempfile() can use backslashes on Windows, but the path is split by "/" below
    tmp_dir <- normalizePath(tmp_dir, winslash = "/")
    df <- data.frame(doc_id = c("doc1", "doc2"), text = c("a", "b"))
    read_ids <- function(files) {
        for (f in files) {
            dir.create(dirname(f), showWarnings = FALSE)
            write.csv(df, f, row.names = FALSE)
        }
        readtext(files, docid_field = "doc_id", text_field = "text")$doc_id
    }

    # number of files below, equal to, and above the number of path components
    depth <- length(strsplit(file.path(tmp_dir, "f.csv"), "/")[[1]])
    # (but always more than one, since otherwise the ids are already unique)
    for (n in unique(pmax(depth + -1:1, 2))) {
        # same directory: distinguished by filename
        names <- sprintf("f%02d.csv", seq_len(n))
        expect_identical(
            read_ids(file.path(tmp_dir, names)),
            paste(rep(names, each = 2), df$doc_id, sep = "/")
        )
        # different directories, same filename: distinguished by directory
        dirs <- sprintf("d%02d", seq_len(n))
        expect_identical(
            read_ids(file.path(tmp_dir, dirs, "f.csv")),
            paste(rep(dirs, each = 2), df$doc_id, sep = "/")
        )
    }

    # directories only partly distinguish the files
    mixed <- c("d1/f.csv", "d1/g.csv", "d2/f.csv")
    expect_identical(
        read_ids(file.path(tmp_dir, mixed)),
        paste(rep(mixed, each = 2), df$doc_id, sep = "/")
    )

    # filename-based ids do not repeat the filename
    expect_identical(
        readtext(file.path(tmp_dir, mixed[c(1, 3)]), text_field = "text")$doc_id,
        c("d1/f.csv.1", "d1/f.csv.2", "d2/f.csv.1", "d2/f.csv.2")
    )
    expect_identical(
        readtext(file.path(tmp_dir, mixed), text_field = "text")$doc_id,
        paste(rep(mixed, each = 2), 1:2, sep = ".")
    )
})

test_that("same ids in files at different directory depths work (#184)", {
    tmp_dir <- tempfile()
    dir.create(file.path(tmp_dir, "b", "c"), recursive = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
    files <- file.path(tmp_dir, c("f.csv", "b/f.csv", "b/g.csv", "b/c/f.csv"))
    df <- data.frame(doc_id = c("doc1", "doc2"), text = c("a", "b"))
    for (f in files) write.csv(df, f, row.names = FALSE)
    ids <- function(i, ...) {
        sort(suppressMessages(readtext(files[i], text_field = "text", ...))$doc_id)
    }

    expect_identical(
        ids(c(1, 2, 4), docid_field = "doc_id"),
        sort(c("doc1", "doc2", "b/doc1", "b/doc2", "b/c/doc1", "b/c/doc2"))
    )
    # without docid_field
    expect_identical(
        ids(1:2),
        sort(c("f.csv.1", "f.csv.2", "b/f.csv.1", "b/f.csv.2"))
    )
    # two files in the same directory need the filename as well
    expect_identical(
        ids(1:3, docid_field = "doc_id"),
        sort(paste(rep(c("f.csv", "b/f.csv", "b/g.csv"), each = 2), df$doc_id, sep = "/"))
    )
    # an id that looks like a prefixed id
    write.csv(data.frame(doc_id = c("doc1", "b/doc1"), text = "a"), files[1], row.names = FALSE)
    expect_false(anyDuplicated(ids(1:2, docid_field = "doc_id")) > 0)
})

test_that("tests for files with doc_id", {
    expect_identical(
        as.character(readtext("../data/csv/withdocid.csv", docid_field = "doc_id", text_field = "text")),
        c(doc1 = "The quick", doc2 = "brown fox", doc3 = "jumped over")
    )
    expect_identical(
        as.character(readtext("../data/csv/withdocid.csv", text_field = "text"))[1],
        c(withdocid.csv.1 = "The quick")
    )
    expect_identical(
        as.character(readtext("../data/ods/withdocid.ods", docid_field = "doc_id", text_field = "text")),
        c(doc1 = "The quick", doc2 = "brown fox", doc3 = "jumped over")
    )
    expect_identical(
        as.character(readtext("../data/xls/withdocid.xls", docid_field = "doc_id", text_field = "text")),
        c(doc1 = "The quick", doc2 = "brown fox", doc3 = "jumped over")
    )
    expect_identical(
        as.character(readtext("../data/json/withdocid.json", docid_field = "doc_id", text_field = "text")),
        c(doc1 = "Lorem ipsum", doc2 = "Dolor sit")
    )
    expect_message(
        readtext("../data/csv/withdocid.csv", text_field = "text"),
        'A field called "doc_id" exists in the file. If you intend to use it as a document identifier, use "docid_field" option.')
    expect_error(
        readtext("../data/xls/withdocid.xls", docid_field = "nonesuch"),
        "There is no field called nonesuch"
    )
    expect_error(
        readtext("../data/xls/withdocid.xls", docid_field = 9000),
        "There is no 9000th field"
    )  
})

test_that("sourcing doc_id works for 1-row tabular files (#160)", {
    df <- data.frame(
        doc_id = "doc1",
        text = "Lorem ipsum",
        docvar1 = "A",
        docvar2 = "C",
        stringsAsFactors = FALSE
    )

    tmp_dir <- tempfile()
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

    f_csv <- file.path(tmp_dir, "a.csv")
    f_tsv <- file.path(tmp_dir, "b.tsv")
    f_json <- file.path(tmp_dir, "c.json")
    f_txt <- file.path(tmp_dir, "d.txt")

    write.csv(df, file = f_csv, row.names = FALSE)
    write.table(df, file = f_tsv, sep = "\t", row.names = FALSE)
    writeLines(jsonlite::toJSON(df), f_json)
    writeLines("Plain text", f_txt)

    rt_csv <- readtext(f_csv, docid_field = "doc_id", text_field = "text")
    expect_identical(
        rt_csv,
        structure(
            data.frame(
                doc_id = "doc1",
                text = "Lorem ipsum",
                docvar1 = "A",
                docvar2 = "C",
                stringsAsFactors = FALSE
            ),
            class = c("readtext", "data.frame")
        )
    )
    expect_identical(
        suppressMessages(readtext(f_csv, text_field = "text"))$doc_id,
        "a.csv"
    )
    expect_identical(
        as.character(readtext(f_tsv, docid_field = "doc_id", text_field = "text")),
        c(doc1 = "Lorem ipsum")
    )
    expect_identical(
        as.character(readtext(f_json, docid_field = "doc_id", text_field = "text")),
        c(doc1 = "Lorem ipsum")
    )
    expect_identical(
        as.character(readtext(c(f_csv, f_txt), docid_field = "doc_id", text_field = "text")),
        c(doc1 = "Lorem ipsum", d.txt = "Plain text")
    )
})

test_that("temporary files from docx and odt files are removed (#180)", {
    temp_dirs <- function() list.files(tempdir(), pattern = "^readtext-")

    before <- temp_dirs()
    readtext("../data/docx/test.docx")
    expect_identical(temp_dirs(), before)
    readtext("../data/odt/test.odt")
    expect_identical(temp_dirs(), before)

    # also when the file cannot be read
    tmp_dir <- tempfile()
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
    f_docx <- file.path(tmp_dir, "bad.docx")
    f_odt <- file.path(tmp_dir, "bad.odt")
    # valid archives, but without the contents expected for the file type
    file.copy("../data/odt/test.odt", f_docx)
    file.copy("../data/docx/test.docx", f_odt)
    expect_error(readtext(f_docx))
    expect_error(readtext(f_odt))
    expect_identical(temp_dirs(), before)
})

test_that("temporary files from zip and tar archives are removed (#180)", {
    temp_dirs <- function() list.files(tempdir(), pattern = "^readtext-")

    before <- temp_dirs()
    archives <- c("../data/zip/test.zip", "../data/tar/test.tar",
                  "../data/targz/test.tar.gz", "../data/tarbz/test.tar.bz")
    for (f in archives) {
        expect_equal(nrow(readtext(f)), 4)
        expect_identical(temp_dirs(), before)
    }
    # several archives in one call
    expect_equal(nrow(readtext(archives)), 16)
    expect_identical(temp_dirs(), before)

    tmp_dir <- tempfile()
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

    # an archive inside an archive
    f_nested <- file.path(normalizePath(tmp_dir, winslash = "/"), "nested.tar")
    file.copy("../data/zip/test.zip", file.path(tmp_dir, "inner.zip"))
    wd <- setwd(tmp_dir)
    tryCatch(utils::tar(f_nested, "inner.zip", tar = "internal"), finally = setwd(wd))
    expect_equal(nrow(readtext(f_nested)), 4)
    expect_identical(temp_dirs(), before)

    # also when a later file is missing, or a file cannot be read
    expect_error(readtext(c("../data/zip/test.zip", "../data/zip/nonexistent.txt")))
    expect_identical(temp_dirs(), before)
    expect_error(readtext("../data/zip/test.zip", encoding = c("UTF-8", "UTF-8")))
    expect_identical(temp_dirs(), before)

    # the archive itself is kept
    expect_true(all(file.exists(archives)))
})

test_that("sep sets the separator of delimited files (#170)", {
    tmp_dir <- tempfile()
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

    write_fields <- function(filename, sep) {
        path <- file.path(tmp_dir, filename)
        writeLines(c(paste("id", "post", "score", sep = sep),
                     paste("1", "Hello there", "1,5", sep = sep),
                     paste("2", "Bye now", "2,5", sep = sep)), path)
        path
    }
    texts <- c("Hello there", "Bye now")

    # an explicit separator applies to every delimited file type
    for (ext in c("csv", "tsv", "tab")) {
        f <- write_fields(paste0("semicolon.", ext), ";")
        rt <- readtext(f, text_field = "post", sep = ";", dec = ",")
        expect_identical(rt$text, texts)
        expect_identical(names(rt), c("doc_id", "text", "id", "score"))
        expect_equal(rt$score, c(1.5, 2.5))
        # including when the encoding is not one that fread() supports
        rt <- readtext(f, text_field = "post", sep = ";", encoding = "latin1")
        expect_identical(rt$text, texts)
    }

    # the defaults depend on the file extension
    f_csv <- file.path(tmp_dir, "comma.csv")
    writeLines(c("id,post", "1,Hello; there", "2,Bye; now"), f_csv)
    expect_identical(readtext(f_csv, text_field = "post")$text,
                     c("Hello; there", "Bye; now"))
    for (ext in c("tsv", "tab")) {
        f <- write_fields(paste0("tabbed.", ext), "\t")
        expect_identical(readtext(f, text_field = "post")$text, texts)
    }

    # other file types ignore it, so that they can be read in the same call
    f_txt <- file.path(tmp_dir, "plain.txt")
    writeLines("Plain; text", f_txt)
    expect_identical(
        readtext(c(file.path(tmp_dir, "semicolon.csv"), f_txt),
                 text_field = "post", sep = ";")$text,
        c("Plain; text", texts)
    )
})

test_that("filenames containing glob characters are read literally (#169)", {
    tmp_dir <- tempfile("literal")
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE))

    f <- file.path(tmp_dir, "test[1].txt")
    writeLines("literal", f)
    expect_identical(readtext(f)$doc_id, "test[1].txt")

    # the literal file is used even if the pattern matches another file
    writeLines("matched", file.path(tmp_dir, "test1.txt"))
    expect_identical(readtext(f)$text, "literal")

    # the pattern still works if there is no such file
    expect_identical(readtext(file.path(tmp_dir, "test[0-9].txt"))$text, "matched")

    # directories
    d <- file.path(tmp_dir, "dir[1]")
    dir.create(d)
    writeLines("in directory", file.path(d, "a.txt"))
    expect_identical(readtext(d)$text, "in directory")
})

test_that("errors for missing files name the file (#173)", {
    expect_error(readtext(c("../data/fox/fox.txt", "../data/fox/nonesuch.txt")),
                 "File '../data/fox/nonesuch.txt' does not exist", fixed = TRUE)
    expect_error(readtext("../data/fox/nonesuch*.txt"),
                 "File '../data/fox/nonesuch*.txt' does not exist", fixed = TRUE)

    expect_error(readtext(character()), "file must specify at least one file location")

    # directories without any files
    tmp_dir <- tempfile("nofiles")
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE))
    expect_error(readtext(tmp_dir), "nofiles")
})

test_that("each encoding is used for the file in the same position", {
    tmp_dir <- tempfile("encodings")
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE))

    text <- "caf\u00e9"
    f_latin1 <- file.path(tmp_dir, "a.csv")
    f_utf8 <- file.path(tmp_dir, "b.csv")
    writeBin(c(charToRaw("text\ncaf"), as.raw(0xe9), charToRaw("\n")), f_latin1)
    writeBin(charToRaw(enc2utf8(paste0("text\n", text, "\n"))), f_utf8)

    sorted <- readtext(c(f_latin1, f_utf8), encoding = c("latin1", "UTF-8"))
    expect_equal(sorted$text, c(text, text))
    expect_identical(
        readtext(c(f_utf8, f_latin1), encoding = c("UTF-8", "latin1")),
        sorted
    )
    # for a glob pattern, the files are in sorted order
    expect_identical(
        readtext(file.path(tmp_dir, "*.csv"), encoding = c("latin1", "UTF-8")),
        sorted
    )
})

test_that("the __MACOSX folder in zip files created on macOS is ignored (#89)", {
    for (f in c("macos_files.zip", "macos_folder.zip")) {
        rt <- readtext(file.path("../data/zip", f))
        expect_identical(rt$doc_id, c("one file.txt", "two.txt"))
        expect_identical(rt$text, c("First text", "Second text"))
    }
})

test_that("RTF files with the extension .doc can be read (#164)", {
    f <- tempfile("rtf", fileext = ".doc")
    on.exit(unlink(f))
    writeLines("{\\rtf1\\ansi Hello from RTF\\par}", f)
    expect_identical(readtext(f)$text, "Hello from RTF")
    expect_identical(readtext(f)$doc_id, basename(f))
})

test_that("docvars from filenames are matched to the documents of each file (#9)", {
    tmp_dir <- tempfile("docvars")
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE))
    write_csv <- function(name, texts) {
        writeLines(c("text,n", paste0(texts, ",", seq_along(texts))), file.path(tmp_dir, name))
    }
    read_docvars <- function(...) {
        readtext(file.path(tmp_dir, "*.csv"), text_field = "text",
                 docvarnames = c("country", "year"), ...)
    }

    # the same number of documents in each file
    write_csv("fr_2002.csv", c("fr one", "fr two"))
    write_csv("uk_2001.csv", c("uk one", "uk two"))
    rt <- read_docvars(docvarsfrom = "filenames")
    expect_identical(rt$text, c("fr one", "fr two", "uk one", "uk two"))
    expect_identical(rt$country, c("fr", "fr", "uk", "uk"))
    expect_identical(rt$year, c(2002L, 2002L, 2001L, 2001L))
    # together with those from the contents of the files
    expect_identical(rt$n, c(1L, 2L, 1L, 2L))

    # different numbers of documents
    write_csv("de_2003.csv", "de one")
    rt <- read_docvars(docvarsfrom = "filenames")
    expect_identical(rt$country, c("de", "fr", "fr", "uk", "uk"))
    rt <- readtext(file.path(tmp_dir, "*.csv"), text_field = "text",
                   docvarsfrom = "filepaths", dvsep = "/")
    expect_identical(rt[[ncol(rt)]], rep(c("de_2003.csv", "fr_2002.csv", "uk_2001.csv"), c(1, 2, 2)))
})

test_that("TEI files can be read using an XPath expression (#111)", {
    f <- tempfile(fileext = ".xml")
    on.exit(unlink(f))
    writeLines(paste0(
        '<TEI xmlns="http://www.tei-c.org/ns/1.0"><teiHeader><title>Title</title></teiHeader>',
        '<text><body><p>First.</p><p>Second.</p></body></text></TEI>'
    ), f)
    expect_identical(readtext(f, text_field = "//d1:p", collapse = "\n")$text, "First.\nSecond.")
})
