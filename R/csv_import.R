# csv_import.R
# RStudio-style "Import Dataset" helpers: sniff a delimited text file, build the
# exact read.csv() call for the chosen options, read it, and flag likely mistakes.
# Pure functions only: no reactivity, no `input$`.
#
# The reading code is written first and then evaluated, so the line in the
# exported script is exactly the line that loaded the data in the app.

# ---- Options -------------------------------------------------------------------

DELIMITERS <- c(comma = ",", semicolon = ";", tab = "\t", pipe = "|", whitespace = "")
DELIMITER_LABELS <- c("Comma ( , )" = "comma", "Semicolon ( ; )" = "semicolon", "Tab" = "tab",
                      "Pipe ( | )" = "pipe", "Spaces / whitespace" = "whitespace")
DECIMAL_LABELS <- c("Period ( 1.5 )" = ".", "Comma ( 1,5 )" = ",")
QUOTES <- c(double = "\"", single = "'", none = "")
QUOTE_LABELS <- c("Double quote ( \" )" = "double", "Single quote ( ' )" = "single", "None" = "none")
ENCODING_LABELS <- c("UTF-8" = "UTF-8", "UTF-8 with BOM (Excel 'CSV UTF-8')" = "UTF-8-BOM",
                     "Latin-1 / Windows (older Excel files)" = "latin1")
DEFAULT_NA_STRINGS <- c("", "NA", "N/A", "na", "-", ".")

#' Import options that reproduce the app's classic loader (comma, period decimals).
default_import_options <- function() {
  list(sep = ",", dec = ".", header = TRUE, quote = "\"", na_strings = DEFAULT_NA_STRINGS,
       skip = 0L, encoding = "UTF-8")
}

#' Key ("comma", "semicolon", ...) of a delimiter character.
delimiter_key <- function(sep) {
  key <- names(DELIMITERS)[DELIMITERS == sep]
  if (length(key) == 0) "comma" else key[1]
}

#' Key ("double", "single", "none") of a quote character.
quote_key <- function(quote) {
  key <- names(QUOTES)[QUOTES == quote]
  if (length(key) == 0) "double" else key[1]
}

#' Import options from the dialog's raw values (keys and text), validated.
import_options_from_ui <- function(sep_key, dec, header, quote_key, na_text, na_empty, skip, encoding) {
  skip <- suppressWarnings(as.integer(skip))
  list(
    sep = DELIMITERS[[sep_key]], dec = if (identical(dec, ",")) "," else ".", header = isTRUE(header),
    quote = QUOTES[[quote_key]], na_strings = parse_na_strings(na_text, isTRUE(na_empty)),
    skip = if (length(skip) == 1 && !is.na(skip) && skip > 0) skip else 0L,
    encoding = if (encoding %in% ENCODING_LABELS) encoding else "UTF-8"
  )
}

#' Text for the dialog's "NA strings" box (empty cells have their own checkbox).
na_strings_text <- function(na_strings) paste(setdiff(na_strings, ""), collapse = ", ")

#' Turn the text of an "NA strings" box ("NA, N/A, -") into a vector.
#' `empty = TRUE` also treats empty cells as missing.
parse_na_strings <- function(text, empty = TRUE) {
  vals <- trimws(strsplit(text %||% "", ",", fixed = TRUE)[[1]])
  vals <- unique(vals[nzchar(vals)])
  if (empty) vals <- c("", vals)
  if (length(vals) == 0) "NA" else vals
}

#' A valid R object name for a dataset, from a file name ("Dados campo.csv" -> "Dados_campo").
default_dataset_name <- function(file_name) {
  base <- tools::file_path_sans_ext(basename(file_name %||% ""))
  clean_dataset_name(base)
}

#' Make any text a valid, readable R object name.
clean_dataset_name <- function(name) {
  name <- gsub("[^A-Za-z0-9._]+", "_", trimws(name %||% ""))
  name <- gsub("^_+|_+$", "", name)
  if (!nzchar(name)) return("df")
  make.names(name)
}

# ---- Reading the raw text --------------------------------------------------------

#' Guess the encoding from the bytes: a UTF-8 byte-order mark, valid UTF-8, or Latin-1.
detect_encoding <- function(path, n_bytes = 200000) {
  bytes <- readBin(path, "raw", n = n_bytes)
  if (length(bytes) >= 3 && identical(bytes[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))) return("UTF-8-BOM")
  # A cut in the middle of a multi-byte character must not count as invalid.
  if (length(bytes) == n_bytes) bytes <- bytes[seq_len(max(0, n_bytes - 4))]
  if (validUTF8(rawToChar(bytes[bytes != as.raw(0)]))) "UTF-8" else "latin1"
}

#' First lines of the file as text, in the given encoding.
read_raw_lines <- function(path, n = 50, encoding = "UTF-8") {
  con <- file(path, open = "r", encoding = encoding)
  on.exit(close(con))
  lines <- suppressWarnings(readLines(con, n = n, warn = FALSE))
  sub("^﻿", "", lines)
}

# Text of a line with quoted sections removed, so commas inside "a, b" do not count.
strip_quoted <- function(lines, quote = "\"") {
  if (!nzchar(quote)) return(lines)
  q <- if (quote == "'") "'" else "\""
  gsub(sprintf("%s[^%s]*%s", q, q, q), "", lines)
}

# ---- Sniffing ------------------------------------------------------------------

#' Guess the delimiter from a few lines of text.
#' A candidate is consistent when most lines hold the same (non-zero) number of it.
#' Consistent candidates are tried in the order ; tab | , so that in European
#' files ("1,5;2,3") the semicolon wins even though the decimal commas are
#' consistent too.
detect_delimiter <- function(lines, quote = "\"") {
  lines <- strip_quoted(lines[nzchar(trimws(lines))], quote)
  if (length(lines) == 0) return(",")
  score <- function(ch) {
    counts <- lengths(regmatches(lines, gregexpr(ch, lines, fixed = TRUE)))
    mode <- as.integer(names(which.max(table(counts))))
    c(mode = mode, consistency = if (mode == 0) 0 else mean(counts == mode))
  }
  cands <- c(";", "\t", "|", ",")
  scores <- vapply(cands, score, numeric(2))
  ok <- scores["mode", ] > 0 & scores["consistency", ] >= 0.9
  if (any(ok)) return(cands[ok][1])
  if (any(scores["mode", ] > 0)) return(cands[which.max(scores["consistency", ])])
  # No delimiter character at all: columns separated by spaces, or a single column.
  if (mean(grepl("\\S\\s+\\S", lines)) >= 0.9) "" else ","
}

# Split lines into fields, trimmed and unquoted (good enough for sniffing).
split_fields <- function(lines, sep, quote = "\"") {
  pattern <- if (sep == "") "\\s+" else sep
  lapply(lines, function(l) {
    f <- strsplit(trimws(l), pattern, fixed = sep != "")[[1]]
    f <- trimws(f)
    if (nzchar(quote)) f <- gsub(sprintf("^%s|%s$", quote, quote), "", f)
    f
  })
}

NUM_DOT <- "^[-+]?[0-9]*\\.[0-9]+([eE][-+]?[0-9]+)?$"
NUM_COMMA <- "^[-+]?[0-9]*,[0-9]+([eE][-+]?[0-9]+)?$"
NUM_INT <- "^[-+]?[0-9]+$"

#' Guess the decimal mark: comma when numbers like 3,14 outnumber numbers like 3.14.
#' With a comma delimiter the decimal mark must be a period.
detect_decimal <- function(lines, sep, quote = "\"") {
  if (sep == ",") return(".")
  fields <- unlist(split_fields(lines[-1], sep, quote))
  n_comma <- sum(grepl(NUM_COMMA, fields))
  n_dot <- sum(grepl(NUM_DOT, fields))
  if (n_comma > n_dot) "," else "."
}

#' Guess whether the first line holds column names, by comparing it with the second:
#' TRUE when a field is text on line 1 but a number on line 2 (a name above data);
#' FALSE when line 1 has numbers and the same pattern as line 2 (it is data);
#' TRUE when everything is text (names are the safer guess).
detect_header <- function(lines, sep, dec = ".", quote = "\"") {
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 2) return(TRUE)
  f <- split_fields(lines[1:2], sep, quote)
  num_pattern <- if (dec == ",") paste(NUM_COMMA, NUM_INT, sep = "|") else paste(NUM_DOT, NUM_INT, sep = "|")
  n <- min(lengths(f))
  is_num1 <- grepl(num_pattern, f[[1]][seq_len(n)])
  is_num2 <- grepl(num_pattern, f[[2]][seq_len(n)])
  if (any(!is_num1 & is_num2)) return(TRUE)
  !any(is_num1)
}

#' Sniff a file and return the import options to start the dialog with.
detect_import_options <- function(path, n_lines = 50) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  opts <- default_import_options()
  opts$encoding <- detect_encoding(path)
  lines <- read_raw_lines(path, n_lines, opts$encoding)
  opts$sep <- detect_delimiter(lines, opts$quote)
  opts$dec <- detect_decimal(lines, opts$sep, opts$quote)
  opts$header <- detect_header(lines, opts$sep, opts$dec, opts$quote)
  opts
}

# ---- Code and reading ------------------------------------------------------------

#' The read.csv() family call that loads `file` with these options, as R code.
#' Uses the shortest standard function (read.csv, read.csv2, read.delim) and
#' spells out only the arguments that differ from that function's defaults.
import_code <- function(file, opts = default_import_options(), nrows = NULL) {
  opts <- utils::modifyList(default_import_options(), opts)
  fun <- if (opts$sep == "," && opts$dec == ".") "read.csv"
         else if (opts$sep == ";" && opts$dec == ",") "read.csv2"
         else if (opts$sep == "\t" && opts$dec == ".") "read.delim"
         else "read.csv"
  fun_defaults <- switch(fun, read.csv = list(sep = ",", dec = "."), read.csv2 = list(sep = ";", dec = ","),
                         read.delim = list(sep = "\t", dec = "."))
  args <- r_str(file)
  if (opts$sep != fun_defaults$sep) args <- c(args, paste0("sep = ", r_str(opts$sep)))
  if (opts$dec != fun_defaults$dec) args <- c(args, paste0("dec = ", r_str(opts$dec)))
  if (!isTRUE(opts$header)) args <- c(args, "header = FALSE")
  if (opts$quote != "\"") args <- c(args, paste0("quote = ", r_str(opts$quote)))
  if (!identical(opts$na_strings, "NA")) {
    args <- c(args, sprintf("na.strings = c(%s)", paste(r_str(opts$na_strings), collapse = ", ")))
  }
  if (opts$skip > 0) args <- c(args, sprintf("skip = %d", as.integer(opts$skip)))
  if (opts$encoding != "UTF-8") args <- c(args, paste0("fileEncoding = ", r_str(opts$encoding)))
  if (!is.null(nrows)) args <- c(args, sprintf("nrows = %d", as.integer(nrows)))
  sprintf("%s(%s)", fun, paste(args, collapse = ", "))
}

#' Read a file by evaluating exactly the code `import_code()` writes.
#' `nrows` limits the rows read (for a fast preview).
read_with_options <- function(path, opts = default_import_options(), nrows = NULL) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  code <- import_code(path, opts, nrows)
  df <- tryCatch(
    eval(parse(text = code), envir = new.env(parent = globalenv())),
    error = function(e) stop("Could not read this file with these settings: ", conditionMessage(e), call. = FALSE)
  )
  df
}

# ---- Checks ----------------------------------------------------------------------

#' Plain-English warnings about an import that looks wrong, with the fix to try.
#' `raw_lines` (the file's first lines) lets it compare the chosen delimiter with
#' the one the text suggests. Returns a character vector (empty when all looks fine).
import_warnings <- function(df, opts = default_import_options(), raw_lines = NULL) {
  opts <- utils::modifyList(default_import_options(), opts)
  out <- character(0)
  if (nrow(df) == 0 || ncol(df) == 0) {
    return("No data rows were found. Check the delimiter, the header option and 'Skip first lines'.")
  }

  if (opts$sep == opts$dec) {
    out <- c(out, "The delimiter and the decimal mark are both commas. Use a semicolon delimiter, or a period as decimal mark.")
  }

  if (!is.null(raw_lines) && ncol(df) > 1) {
    guess <- detect_delimiter(raw_lines[seq_along(raw_lines) > opts$skip], opts$quote)
    if (guess != opts$sep) {
      key <- delimiter_key(guess)
      out <- c(out, sprintf("The rows look separated by %s, not by the delimiter you chose. Try 'Delimiter: %s'.",
                            if (key == "whitespace") "spaces" else paste0(key, "s"),
                            names(DELIMITER_LABELS)[DELIMITER_LABELS == key]))
    }
  }

  if (ncol(df) == 1) {
    if (!is.null(raw_lines)) {
      text <- raw_lines[seq_along(raw_lines) > opts$skip]
    } else {
      # read.csv() turns ; and | in names into dots and may move the first field
      # into the row names, so look at the values and row names too.
      text <- c(names(df), utils::head(rownames(df), 20), utils::head(as.character(df[[1]]), 20))
    }
    hits <- vapply(DELIMITERS[c("semicolon", "comma", "tab", "pipe")], function(ch) {
      sum(grepl(ch, text, fixed = TRUE))
    }, numeric(1))
    hits <- hits[DELIMITERS[names(hits)] != opts$sep]
    if (!is.null(raw_lines) && delimiter_key(detect_delimiter(text, opts$quote)) %in% names(hits)) {
      hits[] <- 0
      hits[delimiter_key(detect_delimiter(text, opts$quote))] <- 1
    }
    if (any(hits > 0)) {
      best <- names(hits)[which.max(hits)]
      out <- c(out, sprintf(
        "Only one column was found, but the rows contain '%s' characters. The file probably uses a %s delimiter: try 'Delimiter: %s'.",
        if (best == "tab") "tab" else DELIMITERS[[best]], best, names(DELIMITER_LABELS)[DELIMITER_LABELS == best]))
    } else {
      out <- c(out, "Only one column was found. If the file has several columns, try another delimiter.")
    }
  }

  chr <- names(df)[vapply(df, is.character, logical(1))]
  for (col in chr) {
    v <- trimws(df[[col]][!is.na(df[[col]]) & nzchar(trimws(df[[col]]))])
    if (length(v) == 0) next
    if (opts$dec == "." && mean(grepl(paste(NUM_COMMA, NUM_INT, sep = "|"), v)) >= 0.9 && any(grepl(NUM_COMMA, v))) {
      out <- c(out, sprintf("Column '%s' holds numbers written with a decimal comma (e.g. %s), so it was read as text. Set 'Decimal mark' to Comma.",
                            col, v[grepl(NUM_COMMA, v)][1]))
    } else if (opts$dec == "," && mean(grepl(paste(NUM_DOT, NUM_INT, sep = "|"), v)) >= 0.9 && any(grepl(NUM_DOT, v))) {
      out <- c(out, sprintf("Column '%s' holds numbers written with a decimal point (e.g. %s), so it was read as text. Set 'Decimal mark' to Period.",
                            col, v[grepl(NUM_DOT, v)][1]))
    }
  }

  if (!isTRUE(opts$header) && all(grepl("^V[0-9]+$", names(df)))) {
    first <- vapply(df[1, , drop = FALSE], function(x) as.character(x), character(1))
    if (any(!grepl(paste(NUM_DOT, NUM_COMMA, NUM_INT, sep = "|"), first) & !is.na(first))) {
      out <- c(out, "The first row looks like column names. Tick 'First row contains column names'.")
    }
  }
  out
}

#' Show a text value in quotes, so leading or trailing spaces are visible.
quote_value <- function(v) {
  v <- ifelse(nchar(v) > 40, paste0(substr(v, 1, 37), "..."), v)   # keep very long labels short
  sprintf("'%s'", v)
}

#' "Does my data look right?" Problems read.csv() accepts without complaint but that
#' quietly spoil an analysis, each with the fix. Run on the whole imported table.
#' Returns a character vector (empty when nothing looks odd).
#' `dec` is the decimal mark the file was read with: with dec = ",", numbers like
#' "6,5" are valid numbers, so one bad cell such as "6 cm" must still be reported.
data_quality_notes <- function(df, max_examples = 3, dec = ".") {
  out <- character(0)
  if (nrow(df) == 0 || ncol(df) == 0) return(out)
  # Text that is not valid UTF-8 (file read with the wrong encoding) must not crash the check.
  df[] <- lapply(df, function(v) if (is.character(v)) iconv(v, "UTF-8", "UTF-8", sub = "?") else v)
  show <- function(v) paste(quote_value(utils::head(v, max_examples)), collapse = ", ")

  for (col in names(df)) {
    x <- df[[col]]
    if (is.factor(x)) x <- as.character(x)
    present <- x[!is.na(x)]
    if (is.character(present)) present <- present[nzchar(trimws(present))]

    if (length(present) == 0) {
      out <- c(out, sprintf("Column '%s' is empty (every cell is missing). Delete it, or check that the right file was chosen.", col))
      next
    }

    if (is.character(x)) {
      vals <- unique(present)
      # Numbers stored as text because of a few entries like "<5" or "n.d.".
      # When read with dec = ".", a column of decimal-comma numbers is left to the
      # decimal-mark warning above; with dec = ",", comma numbers are real numbers.
      tv <- trimws(present)
      numeric_like <- !is.na(suppressWarnings(as.numeric(tv))) | grepl(NUM_COMMA, tv)
      bad <- unique(tv[!numeric_like])
      if (mean(numeric_like) >= 0.8 && length(bad) > 0 &&
          (identical(dec, ",") || any(!grepl(NUM_COMMA, tv[numeric_like])))) {
        out <- c(out, sprintf("Column '%s' is mostly numbers, but %s %s not, so R reads the whole column as text and cannot use it as a number. Fix those cells in your spreadsheet (leave a missing value empty), or type them into 'NA strings' here.",
                              col, show(bad), if (length(bad) == 1) "is" else "are"))
        next
      }
      # The same label written in different ways ("Lake", "lake", "Lake ").
      key <- tolower(gsub("\\s+", " ", trimws(iconv(vals, "UTF-8", "UTF-8", sub = "?"))))
      clash <- split(vals, key)
      clash <- clash[lengths(clash) > 1]
      if (length(clash) > 0) {
        first <- clash[[1]]
        out <- c(out, sprintf("Column '%s' has labels that differ only in capitals or spaces (%s), so R counts them as different groups. Write each label one way in your spreadsheet.%s",
                              col, show(first),
                              if (length(clash) > 1) sprintf(" %d other label(s) have the same problem.", length(clash) - 1) else ""))
      }
    }

    if (length(unique(present)) == 1 && length(present) > 1) {
      out <- c(out, sprintf("Column '%s' has the same value (%s) in every row, so it cannot explain or be explained by anything. You can ignore it.",
                            col, quote_value(present[1])))
      next
    }

    # Every value different: an ID or a label, not a group or a measurement.
    if (length(present) >= 10 && !anyDuplicated(present)) {
      if (is.character(x)) {
        out <- c(out, sprintf("Column '%s' has a different value in every row (e.g. %s), so it looks like an ID or a name. Use it to identify rows, not as a group or a predictor.",
                              col, show(present)))
      } else if (is.numeric(x) && isTRUE(all(present == seq_along(present))) && !is_time_column(x, col)) {
        # A time column (day, year, ...) may also run 1, 2, 3: that is a real predictor.
        out <- c(out, sprintf("Column '%s' just counts the rows (1, 2, 3, ...), so it looks like a row number. Do not use it as a predictor.", col))
      }
    }
  }

  # Completely empty rows (Excel's trailing ",,,") are reported as empty, not as copies.
  empty_row <- rowSums(!is.na(df)) == 0
  if (any(empty_row)) {
    out <- c(out, sprintf("%d row(s) are completely empty. Delete them in your spreadsheet.", sum(empty_row)))
  }
  dup <- which(duplicated(df) & !empty_row)
  if (length(dup) > 0) {
    out <- c(out, sprintf("%d row(s) are exact copies of an earlier row (first copy: data row %d). If they were typed twice by mistake, delete the copies; if they are real repeat measurements, keep them.",
                          length(dup), dup[1]))
  }
  out
}

# ---- Data preview table -------------------------------------------------------------

#' Shorten long text cells for the preview and keep the full text as a hover tooltip.
#' Returns HTML strings (already escaped), so the table must be built with escape = FALSE.
preview_cells_html <- function(df, max_chars = 40) {
  for (i in seq_along(df)) {
    x <- df[[i]]
    # JSON has no Inf / NaN (they arrive as null, drawn like NA), so such columns go as text.
    if (is.numeric(x) && any(is.nan(x) | is.infinite(x))) {
      df[[i]] <- ifelse(is.na(x) & !is.nan(x), NA_character_, as.character(x))
      next
    }
    if (is.logical(x)) {
      df[[i]] <- ifelse(is.na(x), NA_character_, ifelse(x, "TRUE", "FALSE"))
      next
    }
    if (!(is.character(x) || is.factor(x))) next
    x <- as.character(x)
    ok <- !is.na(x)
    long <- ok & nchar(x, type = "chars", allowNA = TRUE) > max_chars
    long[is.na(long)] <- FALSE
    out <- x
    out[ok] <- htmltools::htmlEscape(x[ok])
    out[long] <- sprintf('<span title="%s">%s&hellip;</span>',
                         htmltools::htmlEscape(x[long], attribute = TRUE),
                         htmltools::htmlEscape(substr(x[long], 1, max_chars - 1)))
    df[[i]] <- out
  }
  df
}

#' DT options for a table that can be wide and long: DT owns both scrollbars, so the
#' column names stay on top and the sideways scrollbar sits at the bottom of a fixed-height
#' box (always in view), not at the bottom of the whole table.
scroll_table_options <- function(height = "45vh", fixed_first = TRUE) {
  opts <- list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE,
               scrollY = height, scrollCollapse = TRUE)
  if (fixed_first) opts$fixedColumns <- list(leftColumns = 1)
  opts
}

#' Missing values arrive in the browser as null; draw them as a grey "NA" so they differ
#' from empty text (the preview is where users check the missing-value settings).
PREVIEW_NA_RENDER <- "function(data, type) { return data === null ? (type === 'display' ? '<span class=\"ema-na\">NA</span>' : 'NA') : data; }"

#' Freeze the first column only when it is not too wide (IDs like
#' "WH-250m_1_Constant_WT_09/06/2021" still qualify). Width is judged in characters (name
#' and cells). In a narrow dialog the browser also unfreezes it while it would take more
#' than 40% of the visible width (emaAdjustTables in EMA.R).
narrow_first_column <- function(df, max_chars = 40) {
  if (ncol(df) < 2) return(FALSE)
  x <- as.character(df[[1]])
  w <- c(nchar(names(df)[1], allowNA = TRUE), nchar(x[!is.na(x)], allowNA = TRUE))
  w[is.na(w)] <- Inf
  max(w, 0) <= max_chars
}

#' The import dialog's data preview: header fixed, first column fixed if narrow, one scroll area.
preview_datatable <- function(df, height = "45vh", max_chars = 40) {
  stopifnot(requireNamespace("DT", quietly = TRUE))
  opts <- scroll_table_options(height, fixed_first = narrow_first_column(df))
  opts$columnDefs <- list(list(targets = "_all", render = DT::JS(PREVIEW_NA_RENDER)))
  # escape = FALSE (cells are escaped above), so the column names are escaped here.
  DT::datatable(preview_cells_html(df, max_chars), rownames = FALSE, escape = FALSE,
                colnames = htmltools::htmlEscape(names(df)),
                class = "compact nowrap stripe", extensions = "FixedColumns",
                options = opts)
}
