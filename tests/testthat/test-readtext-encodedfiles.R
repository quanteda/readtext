context("test ability to load encoded files correctly")

test_that("test readtext encoding parameter: ASCII encoded file, read as UTF-8: (should work)", {
    skip_on_cran()
    FILEDIR <- "../data/encoding"
    utf8_bytes <- data.table::fread(file.path(FILEDIR, "UTF-8__bytes.tsv"))[[1]]
    rt <- readtext(file.path(FILEDIR, "UTF-8__characters.txt"), encoding = "utf-8")
    expect_equal(
        as.numeric(charToRaw(as.character(rt))),
        utf8_bytes
    )
})

test_that("test readtext encoding parameter: UTF-8 encoded file, read as UTF-16 (should not work)", {
    skip_on_cran()
    # whether this also warns about invalid input depends on the byte order that
    # the platform's iconv assumes for UTF-16 without a byte order mark
    misread_texts <- suppressWarnings(
        as.character(readtext(file.path("../data/encoding", 
                                        "UTF-8__characters.txt"), 
                              encoding = "utf-16"))
    )
    utf8_bytes <- data.table::fread(file.path("../data/encoding", 
                                              "UTF-8__bytes.tsv"))[[1]]
    expect_false(
        identical(as.integer(charToRaw(misread_texts)), utf8_bytes)
    )
})

test_that("test encoding handling (skipped on travis and CRAN", {
    skip_on_cran()
    skip_on_os("windows")

    # Currently, these encodings don't work for reasons that seem unrelated
    # to quanteda, and are either a problem in base R or on travis-ci
    broken_encodings <- c(
        "437", "850", "852", "855", "857", "860", "861", "862", "863", "865", 
        "869", "BIG5-HKSCS", "CHINESE", "CP1251", "CP1255", "CP1256", "CP1361",
        "CP154", "CP737", "CP858", "CP864", "CP856", "CP932", "CP950", "EUC-JISX0213", 
        "EUC-JP", "EUC-KR", "GB18030", "HEBREW", "HZ","ISO-2022-JP-1", "ISO-2022-JP-2", 
        "ISO-2022-JP-3", "ISO-8859-11", "ISO-IR-166", "KOI8-R",
        "UNICODE-1-1-UTF-7",
        "MACCENTRALEUROPE", "MACCYRILLIC", "MACGREEK", "MACICELAND", "MACTURKISH",
        "MS_KANJI", "SHIFT_JISX0213"
    )
    
    
    FILEDIR <- "../data/encoding"
    
    filenames <- list.files(FILEDIR, "*__characters.txt$")
    parts <- strsplit(gsub(".txt$", "", filenames), "__")
    fileencodings <- sapply(parts, "[", 1)
    
    fileencodings <- fileencodings[!(fileencodings %in% broken_encodings)]
    filenames <- file.path(FILEDIR, paste0(fileencodings,  "__characters.txt"))
    
    for (i in 1:length(fileencodings)) {
        filename <- filenames[[i]]
        encoding <- fileencodings[[i]]
        
        test_that(paste("test readtext encoding parameter, encoding", encoding), {
            characters <- as.numeric(charToRaw(
                as.character(readtext(filename, encoding=fileencodings[[i]]))
            ))
            bytes <- data.table::fread(gsub("__characters.txt", "__bytes.tsv", filename))[[1]]
            expect_equal(characters, bytes)
        })
    }
    
    # Test loading all these files at once with different encodings
    encodedreadtxts <- readtext(filenames, encoding = fileencodings)
    expect_equal(dim(encodedreadtxts), c(39, 2))
})

test_that("delimited files are converted from the encoding specified", {
    tmp_dir <- tempfile("delimited")
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE))
    write_encoded <- function(name, text, encoding) {
        f <- file.path(tmp_dir, name)
        writeBin(iconv(enc2utf8(text), "UTF-8", encoding, toRaw = TRUE)[[1]], f)
        f
    }

    russian <- "\u041f\u0440\u0438\u0432\u0435\u0442"
    french <- "caf\u00e9"
    for (enc in c("windows-1251", "UTF-16LE", "UTF-8", "utf-8")) {
        f <- write_encoded("russian.csv", paste0("id,text\n1,", russian, "\n2,b\n"), enc)
        rt <- readtext(f, text_field = "text", encoding = enc)
        expect_equal(rt$text, c(russian, "b"), info = enc)
        expect_equal(rt$id, 1:2, info = enc)
    }
    for (enc in c("latin1", "LATIN1", "ISO-8859-1")) {
        f <- write_encoded("french.tsv", paste0("id\ttext\n1\t", french, "\n"), enc)
        rt <- readtext(f, text_field = "text", encoding = enc)
        expect_equal(rt$text, french, info = enc)
    }

    # as for the same text in a plain text file
    f_txt <- write_encoded("russian.txt", russian, "windows-1251")
    f_csv <- write_encoded("russian.csv", paste0("text\n", russian, "\n"), "windows-1251")
    skip_if_not(l10n_info()[["UTF-8"]])
    expect_equal(readtext(f_txt, encoding = "windows-1251")$text,
                 readtext(f_csv, encoding = "windows-1251")$text)

    # characters that are not valid in the encoding
    f <- write_encoded("notascii.csv", paste0("text\n", french, "\n"), "UTF-8")
    expect_warning(rt <- readtext(f, encoding = "ASCII"), "notascii.csv")
    expect_identical(nrow(rt), 1L)
    expect_silent(readtext(f, encoding = "ASCII", verbosity = 0))
})

test_that("a warning is given for texts that are not valid UTF-8 (#108)", {
    skip_if_not(l10n_info()[["UTF-8"]])
    tmp_dir <- tempfile("invalid")
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE))

    latin1 <- c(charToRaw("caf"), as.raw(0xe9), charToRaw("\n"))
    f_txt <- file.path(tmp_dir, "latin1.txt")
    f_csv <- file.path(tmp_dir, "latin1.csv")
    f_ok <- file.path(tmp_dir, "ok.txt")
    writeBin(latin1, f_txt)
    writeBin(c(charToRaw("text\n"), latin1), f_csv)
    writeBin(charToRaw(enc2utf8("caf\u00e9\n")), f_ok)

    for (f in c(f_txt, f_csv)) {
        expect_warning(readtext(f, encoding = "UTF-8"), basename(f), fixed = TRUE)
        expect_silent(readtext(f, encoding = "UTF-8", verbosity = 0))
        expect_silent(readtext(f, encoding = "latin1"))
    }
    # text after the invalid character is not lost
    writeBin(c(latin1, charToRaw("second line\n")), f_txt)
    expect_warning(rt <- readtext(f_txt, encoding = "UTF-8"), "latin1.txt")
    expect_match(rt$text, "second line", fixed = TRUE, useBytes = TRUE)
    expect_silent(readtext(f_ok, encoding = "UTF-8"))

    # one warning, naming only the files affected
    w <- capture_warnings(readtext(c(f_txt, f_csv, f_ok), encoding = "UTF-8"))
    expect_length(w, 1)
    expect_match(w, "latin1.txt", fixed = TRUE)
    expect_match(w, "latin1.csv", fixed = TRUE)
    expect_false(grepl("ok.txt", w, fixed = TRUE))
})
