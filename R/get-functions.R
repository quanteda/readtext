## txt format
get_txt <- function(path, source, encoding = "native.enc", ...) {
    if (toupper(encoding) %in% c("UTF-8", "UTF8")) {
        # mark the encoding instead of converting it, since a connection that
        # converts the text drops everything after any invalid character
        con <- file(path, ...)
        txt <- readLines(con, warn = FALSE, encoding = "UTF-8")
    } else {
        con <- file(path, encoding = encoding, ...)
        txt <- readLines(con, warn = FALSE)
    }
    txt <- paste(txt, collapse = "\n")
    close(con)
    data.frame(text = txt, stringsAsFactors = FALSE)
}

## csv format
get_csv <- function(path, text_field, docid_field, encoding, source, verbosity = 1,
                    colClasses = NULL, ...) {

    input <- path
    if (encoding %in% c("native.enc", "unknown", "")) {
        encoding <- if (l10n_info()[["UTF-8"]]) "UTF-8" else "unknown"
    } else if (toupper(encoding) %in% c("UTF-8", "UTF8", "UTF-8-BOM")) {
        encoding <- "UTF-8"
    } else if (encoding != "Latin-1") {
        # fread() does not support other encodings, so convert the file first
        input <- tempfile("readtext-", fileext = ".csv")
        on.exit(unlink(input), add = TRUE)
        convert_to_utf8(path, input, encoding, verbosity)
        encoding <- "UTF-8"
    }
    read_fields <- function(colClasses) {
        data.table::fread(input = input, colClasses = colClasses,
                          data.table = FALSE, stringsAsFactors = FALSE, encoding = encoding, ...)
    }
    fields <- read_fields(colClasses)
    result <- sort_fields(fields, path, text_field)
    # fread() reads texts such as "007" or "1.50" as numbers, so read them again
    # as character, unless 'select' sets the types
    if (!is.character(fields[[text_field[1]]]) && is.null(names(list(...)$select)))
        result$text <- suppressWarnings(read_fields("character"))[[text_field[1]]]
    result <- add_docid(result, path, docid_field)
    return(result)
}

# Write a copy of a file that is converted to UTF-8. This converts the bytes, so
# that the result does not depend on the locale.
convert_to_utf8 <- function(path, path_utf8, encoding, verbosity = 1) {
    bytes <- list(readBin(path, "raw", file.size(path)))
    result <- iconv(bytes, from = encoding, to = "UTF-8")
    if (is.na(result)) {
        if (verbosity >= 1)
            warning("File '", path, "' contains characters that are not valid in the encoding ",
                    encoding, ".", call. = FALSE)
        result <- iconv(bytes, from = encoding, to = "UTF-8", sub = "byte")
    }
    writeBin(charToRaw(result), path_utf8)
}

#  Dispatch to get_json_object or get_json_tweets depending on whether 
#  it looks like a twitter json file
get_json <- function(path, text_field, docid_field, encoding, source, verbosity = 1, ...) {

    if (!source %in% c("auto", "twitter"))
        stop("'twitter' is the only source type available for json")
    
    if (source == "twitter") {
        return(get_json_tweets(path, verbosity, ...))
    } else {
        if (is.numeric(text_field))
            stop("Cannot use numeric text_field with json file")
        result <- get_json_object(path, verbosity, ...)
        if (is.null(result)){
            result <- get_json_lines(path, text_field, verbosity, ...)
        } 
        if (!is.null(result)){
            result <- sort_fields(result, path, text_field)
            result <- add_docid(result, path, docid_field)
            return(result)
        }
        stop("This JSON file format is not supported.", call. = FALSE)
    }
}

## Twitter json
get_json_tweets <- function(path, verbosity = 1, ...) {
    # if (!requireNamespace("streamR", quietly = TRUE))
    #     stop("You must have streamR installed to read Twitter json files.")
    # read raw json data
    #txt <- readLines(path, warn = FALSE, ...)
    tryCatch({
        streamR::parseTweets(path, verbose = FALSE, ...)
    },
        error = function(e) {
        if (verbosity >= 1)
            stop("Doesn't look like Tweets JSON file, trying general JSON.")
        return(NULL)
    })
}

## general json
#' @importFrom data.table setDT
get_json_object <- function(path, verbosity = 1, ...) {
    # if (!requireNamespace("jsonlite", quietly = TRUE))
    #     stop("You must have jsonlite installed to read json files.")
    #as.data.frame(jsonlite::fromJSON(path, flatten = TRUE, ...), stringsAsFactors = FALSE)
    tryCatch({
        data.table::setDT(flatten_object(
            jsonlite::read_json(path, simplifyVector = TRUE, flatten = TRUE)))
    },
    error = function(e) {
        if (verbosity >= 1)
            message("File doesn't contain a single valid JSON object.")
        return(NULL)
    })
}

#' @importFrom data.table rbindlist
get_json_lines <- function(path, text_field, verbosity = 1, ...) {
    # if (!requireNamespace("jsonlite", quietly = TRUE))
    #     stop("You must have jsonlite installed to read json files.")

    tryCatch({
        lines <- readLines(path, warn = FALSE)
        #jsonlite::fromJSON(lines[1], flatten = TRUE, ...) # this line seems not doing anything...
        result <- data.table::rbindlist(
            lapply(lines, function(x) object_to_row(flatten_object(
                jsonlite::fromJSON(stri_trim(x), flatten = TRUE, ...)), text_field[1])),
            use.names = TRUE, fill = TRUE
        )
        # drop the empty field "user" of lines with "user": null, if other lines
        # have fields such as "user.name"
        is_parent <- vapply(names(result), function(x) any(startsWith(names(result), paste0(x, "."))), logical(1))
        is_empty <- vapply(result, function(x) all(is.na(x)), logical(1))
        result[, !(is_parent & is_empty), with = FALSE]
    },
    error = function(e) {
        if (verbosity >= 1)
            stop("This JSON file format is not supported.", call. = FALSE)
    })
}

# Make separate fields of nested objects, such as "user.name". In jsonlite,
# flatten = TRUE does this for the objects in an array, but not for one object.
flatten_object <- function(x) {
    nested <- vapply(x, function(i) is.list(i) && !is.data.frame(i) && !is.null(names(i)), logical(1))
    if (any(nested))
        x <- flatten_object(c(x[!nested], unlist(x[nested], recursive = FALSE)))
    x
}

# Make one row of the fields of an object. An array stays in one field, so that
# it does not repeat the document. If the text field is an array, every element
# is a document, and arrays of the same length belong to these documents.
object_to_row <- function(x, text_field) {
    if (is.data.frame(x)) # a line can also hold an array of objects
        return(x)
    x[lengths(x) == 0] <- NA
    is_array <- vapply(x, is.list, logical(1)) | !lengths(x) %in% c(1, length(x[[text_field]]))
    x[is_array] <- lapply(x[is_array], list)
    x
}


## flat xml format
get_xml <- function(path, text_field, docid_field, encoding, source, collapse = "", verbosity = 1, 
                    ...) {
    # TODO: encoding param is ignored
    # if (!requireNamespace("XML", quietly = TRUE))
    #     stop("You must have XML installed to read XML files.")

    if (is_probably_xpath(text_field)) {
        xml <- xml2::read_xml(path)
        txt <- xml2::xml_text(xml2::xml_find_all(xml, text_field), ...)
        txt <- paste0(txt, collapse = collapse)
        return(data.frame(text = txt, stringsAsFactors = FALSE))
    } else {
        xml <- xml2::read_xml(path)
        result <- xml2_to_dataframe(xml)
        if (is.numeric(text_field)) {
            if (text_field > ncol(result)) 
                stop(paste0("There is no ", text_field, "th field in file ", path))
            if (verbosity >= 1) {
                warning(paste("You should specify text_field by name rather than by index, unless",
                              "you're certain that your XML file's fields are always in the same order."))
            }
        }

        # Because XML::xmlToDataFrame doesn't impute column types, we have to do it
        # ourselves, to match get_csv's behaviour
        result <- sort_fields(result, path, text_field, impute_types = TRUE)
        add_docid(result, path, docid_field)
    }
}

get_html <- function(path, encoding, source, verbosity = 1, ...) {

    if (!source %in% c("auto", "nexis"))
        stop("'nexis' is the only source type available for HTML.")
    
    if (source == "nexis") {
        return(get_nexis_html(path, verbosity = verbosity, ...))
        tryCatch({
            #return(get_nexis_html(path, ...))
        },
        error = function(e) {
            if (verbosity >= 1) stop("Doesn't look like Nexis HTML file")
        })
    } else {
        # http://stackoverflow.com/a/3195926
        # html <- XML::htmlTreeParse(path, useInternal = TRUE)
        # txt <- XML::xpathApply(html, "//body//text()[not(ancestor::script)][not(ancestor::style)][not(ancestor::noscript)]",
        #                        XML::xmlValue)
        html <- xml2::read_html(path)
        txt <- xml2::xml_text(xml2::xml_find_all(html, "//body//text()[not(ancestor::script)][not(ancestor::style)][not(ancestor::noscript)]"))
        txt <- txt[stri_trim(txt) != ""]
        txt <- paste0(txt, collapse = "\n")

        data.frame(text = txt, stringsAsFactors = FALSE)
    }
}


get_pdf <- function(path, source, ...) {

    txt <- pdftools::pdf_text(as.character(path))
    txt <- paste0(txt, collapse = "\n")
    Encoding(txt) <- "UTF-8"
    data.frame(text = txt, stringsAsFactors = FALSE)
}

get_odt <- function(path, source, ...) {
	dir <- dirname(extract_archive(path, ignore_missing = FALSE))
	on.exit(unlink(dir, recursive = TRUE), add = TRUE)
	path <- file.path(dir, "content.xml")
	
	xml <- xml2::read_xml(path)
	# tabs, line breaks and repeated spaces are elements without text content
	tabs <- xml2::xml_find_all(xml, "//text:tab")
	xml2::xml_text(tabs) <- "\t"
	breaks <- xml2::xml_find_all(xml, "//text:line-break")
	xml2::xml_text(breaks) <- "\n"
	spaces <- xml2::xml_find_all(xml, "//text:s")
	xml2::xml_text(spaces) <- strrep(" ", as.integer(xml2::xml_attr(
		spaces, "text:c", ns = xml2::xml_ns(xml), default = "1")))
	txt <- xml2::xml_text(xml2::xml_find_all(xml, "//text:h | //text:p")) # headings and paragraphs
	
	txt <- txt[!grepl("^\\s*$", txt)] # Remove text which is just whitespace
	txt <- paste0(txt, collapse = "\n")
	
	data.frame(text = txt, stringsAsFactors = FALSE)
}

get_docx <- function(path, source, ...) {
    dir <- dirname(extract_archive(path, ignore_missing = FALSE))
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    path <- file.path(dir, "word", "document.xml")

    xml <- xml2::read_xml(path)
    # tabs, line breaks and non-breaking hyphens are elements without text content
    tabs <- xml2::xml_find_all(xml, "//w:r/w:tab")
    xml2::xml_text(tabs) <- "\t"
    breaks <- xml2::xml_find_all(xml, "//w:r/w:br | //w:r/w:cr")
    xml2::xml_text(breaks) <- "\n"
    hyphens <- xml2::xml_find_all(xml, "//w:r/w:noBreakHyphen")
    xml2::xml_text(hyphens) <- "-"
    txt <- xml2::xml_text(xml2::xml_find_all(xml, "//w:p"))
    
    # xml <- XML::xmlTreeParse(path, useInternalNodes = TRUE)
    # txt <- XML::xpathApply(xml, "//w:p", XML::xmlValue)
    txt <- txt[!grepl("^\\s*$", txt)] # Remove text which is just whitespace
    txt <- paste0(txt, collapse = "\n")

    data.frame(text = txt, stringsAsFactors = FALSE)
}

get_doc <- function(path, source, ...) {

    # RTF files are sometimes saved with the extension .doc
    if (identical(readBin(path, "raw", 5), charToRaw("{\\rtf")))
        return(get_rtf(path, source, ...))

    path <- normalizePath(path)
    txt <- antiword::antiword(as.character(path))

    # tryCatch({
    #     txt <- system2("antiword", shQuote(normalizePath(f)), stdout = TRUE)
    # },
    # error = function(e) {
    #     if (grepl("error in running command", e)) {
    #         stop(e, "Please check whether antiword is installed. You can download it from http://www.winfield.demon.nl/")
    #     } else {
    #     stop(e)
    #     }
    # })
    txt <- paste0(txt, collapse = "\n")
    txt <- trimws(txt)
    data.frame(text = txt, stringsAsFactors = FALSE)
}

get_rtf <- function(path, source, ...) {
    path <- normalizePath(path)
    txt <- striprtf::read_rtf(as.character(path))
    txt <- paste0(txt, collapse = "\n")
    txt <- trimws(txt)
    data.frame(text = txt, stringsAsFactors = FALSE)
}

# Read the sheets of a spreadsheet, using the arguments in ... that the reader
# has. The others can be for another file type in the same call.
read_sheets <- function(reader, path, sheet, ...) {
    args <- list(...)
    args <- args[names(args) %in% names(formals(reader))]
    # a range such as "Sheet1!A1:B2" names the sheet, so read it only once
    if (!is.na(cellranger::as.cell_limits(args$range)$sheet))
        return(list(do.call(reader, c(list(path), args))))
    lapply(sheet, function(x) do.call(reader, c(list(path, sheet = x), args)))
}

get_excel <- function(path, text_field, docid_field, source, sheet = NULL, ...) {
    if (is.null(sheet))
        sheet <- readxl::excel_sheets(path)
    sheets <- read_sheets(readxl::read_excel, path, sheet, ...)

    if (length(unique(sapply(sheets, ncol))) != 1) {
        warning("Not all worksheets in file \"", path, "\" have the same number of columns.")
    }

    result <- data.table::rbindlist(sheets, fill = TRUE)
    result <- sort_fields(result, path, text_field, impute_types = TRUE)
    result <- add_docid(result, path, docid_field)
    return(result)
}


get_ods <- function(path, text_field, docid_field, source, sheet = NULL, ...) {
    if (is.null(sheet))
        sheet <- readODS::list_ods_sheets(path)
    suppressMessages(
        sheets <- read_sheets(readODS::read_ods, path, sheet, ...)
    )

    if (length(unique(sapply(sheets, ncol))) != 1)
        warning("Not all worksheets in file \"", path, "\" have the same number of columns.")

    result <- data.table::rbindlist(sheets, fill = TRUE)
    result <- sort_fields(result, path, text_field, impute_types = TRUE)
    result <- add_docid(result, path, docid_field)
    return(result)
}


xml2_to_dataframe <- function(xml) {
    xml_list <- xml2::as_list(xml)
    depth_check <- function(this, thisdepth = 0) {
        if (!is.list(this)) {
            return(thisdepth)
        } else if (thisdepth > 3) {
            return(thisdepth)
        } else {
            return(max(unlist(lapply(this, depth_check, thisdepth = thisdepth + 1))))    
        }
    }
    if (depth_check(xml_list[[1]]) != 3) {
        stop("The xml format does not fit for the extraction without xPath\n  Use xPath method instead")
    }
    ret <- data.table::rbindlist(xml_list[[1]], fill = TRUE)
    data.table::setDF(ret)
    return(ret)
}
