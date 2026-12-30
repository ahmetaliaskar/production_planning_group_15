# =====================================================================
# Shared tools for all Forecasting modules
# Nahmias, Chapter 2
#
# Notation used in every module:
#   D_t  = observed demand in period t        (t = 1, ..., n)
#   F_t  = one-step-ahead forecast for period t, made at the end of t-1
#   e_t  = F_t - D_t                           (forecast error)
#   MAD  = mean of |e_t|
#   MSE  = mean of e_t^2
#   MAPE = mean of |e_t / D_t| x 100
#
# This file has no tab of its own. It contains:
#   1) reading Excel / csv files
#   2) error measures and the parameter search
#   3) small pieces of screen used by every module
#   4) the common outputs (plot, error table, period table)
# =====================================================================


# ---------------------------------------------------------------------
# 1) READING THE DATA FILE
# ---------------------------------------------------------------------

# Reads an .xlsx / .xls (first sheet) or .csv file into a data frame.
read_data_file <- function(path, file_name) {
  ext <- tolower(tools::file_ext(file_name))
  if (ext %in% c("xlsx", "xls")) return(read_excel_sheet(path, 1))
  if (ext %in% c("csv", "txt")) return(read_csv_text(read_text_file(path)))
  stop("Please upload an .xlsx, .xls or .csv file.")
}

# One sheet of an Excel file.
read_excel_sheet <- function(path, sheet) {
  read <- function(...) as.data.frame(readxl::read_excel(path, sheet = sheet, .name_repair = "minimal", ...))
  top <- read(range = readxl::cell_limits(c(1, 1), c(15, NA)), col_names = FALSE, col_types = "text")
  skip <- title_rows(top)
  df <- read(skip = skip)
  if (first_row_is_data(names(df), df)) name_columns(read(skip = skip, col_names = FALSE))
  else name_columns(df, names(df))
}

# The text of a csv file. It can be UTF-8, UTF-16 ("Unicode text" of Excel) or
# Windows-1254 (Turkish letters such as S, I with dots).
read_text_file <- function(path) {
  raw <- readBin(path, "raw", file.info(path)$size)
  starts <- function(...) identical(utils::head(raw, ...length()), as.raw(c(...)))
  if (starts(0xFF, 0xFE)) return(iconv(list(raw[-(1:2)]), "UTF-16LE", "UTF-8"))
  if (starts(0xFE, 0xFF)) return(iconv(list(raw[-(1:2)]), "UTF-16BE", "UTF-8"))
  if (starts(0xEF, 0xBB, 0xBF)) raw <- raw[-(1:3)]       # byte order mark
  text <- rawToChar(raw[raw != as.raw(0)])
  Encoding(text) <- "unknown"
  text <- if (validUTF8(text)) text else iconv(text, "windows-1254", "UTF-8")
  Encoding(text) <- "UTF-8"
  text
}

# A table saved as text -> data frame.
read_csv_text <- function(text) {
  csv <- csv_cells(text)
  cells <- csv$cells[seq_len(nrow(csv$cells)) > title_rows(csv$cells), , drop = FALSE]
  numbers <- function(x) { x[] <- lapply(x, csv_column, decimal = csv$decimal); x }
  first <- unlist(cells[1, ], use.names = FALSE); rest <- numbers(cells[-1, , drop = FALSE])
  out <- if (first_row_is_data(first, rest)) name_columns(numbers(cells)) else name_columns(rest, first)
  attr(out, "notes") <- c(attr(out, "notes"), unlist(lapply(cells, unclear_note, decimal = csv$decimal))[1])
  out
}

# The cells (all text) and the decimal sign that belongs to their separator: ";" is
# written by a Turkish Excel ("," decimal sign, "." thousands), "," by an English one.
csv_cells <- function(text) {
  text <- gsub("\r\n?", "\n", text)
  # a cell can be written in quotes; any other quote belongs to the text (5" pipe)
  cell <- gregexpr("(?<=^|\n|[;,\t]) *\"[^\"]*+(\"\"[^\"]*+)*+\" *(?=$|\n|[;,\t])", text, perl = TRUE)
  regmatches(text, cell, invert = TRUE) <- lapply(regmatches(text, cell, invert = TRUE), gsub, pattern = "\"", replacement = "\u2033")
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  empty <- !grepl("[^[:space:]]", lines); rows <- lines
  lines <- lines[!empty]
  if (length(lines) == 0) stop("The file is empty.")
  plain <- gsub("\"[^\"]*\"", "", lines)                    # signs inside quotes do not separate cells
  used <- function(sign) mean(grepl(sign, utils::head(plain, 10), fixed = TRUE)) >= 0.5
  sep <- if (used(";")) ";" else if (used("\t")) "\t" else ","
  with_comma <- grep(",", plain[-1], value = TRUE, fixed = TRUE)
  decimal_commas <- sep == "," && !grepl(",", plain[1], fixed = TRUE) && length(with_comma) > 0 && !anyNA(as_number(with_comma))
  # In a file with one column an empty line between two numbers is a period without a
  # demand, except if the lines are written with an empty line after each of them.
  if (decimal_commas || !any(grepl(sep, plain, fixed = TRUE))) {
    number <- which(!empty)[!is.na(as_number(gsub("\"", "", lines)))]
    gap <- which(empty); gap <- gap[gap > min(number, Inf) & gap < max(number, 0)]
    if (length(gap) >= length(number) - 1) gap <- integer(0)
    rows[gap] <- "\"\""
    lines <- rows[sort(c(which(!empty), gap))]
  }
  text <- paste(lines, collapse = "\n")
  if (decimal_commas) return(list(cells = data.frame(V1 = trimws(gsub("\"", "", lines))), decimal = NA))
  con <- textConnection(text, encoding = "UTF-8"); on.exit(close(con))
  width <- max(utils::count.fields(con, sep = sep, quote = "\"", comment.char = ""), 1, na.rm = TRUE)
  cells <- utils::read.table(text = text, sep = sep, quote = "\"", comment.char = "", header = FALSE, fill = TRUE,
                             col.names = paste0("V", seq_len(width)), colClasses = "character", strip.white = TRUE,
                             blank.lines.skip = FALSE, encoding = "UTF-8")
  cells[] <- lapply(cells, gsub, pattern = "\u2033", replacement = "\"", fixed = TRUE)
  list(cells = cells, decimal = switch(sep, ";" = ",", "," = ".", NA))
}

# Numbers of a csv column. Codes such as 00123 and columns with text or percent signs stay
# text; there the numbers are written in plain form (1.234,5 -> 1234.5), so they are read
# alike later.
csv_column <- function(x, decimal) {
  v <- as_number(x, decimal); percent <- grepl("%", x, fixed = TRUE)
  filled <- !is.na(x) & x != ""
  if (!any(filled) || any(grepl("^0[0-9]", x))) return(x)
  if (!anyNA(v[filled]) && !any(percent)) return(v)
  signs <- !is.na(v) & grepl("[.,]", x)
  x[signs] <- paste0(number_text(v[signs]), ifelse(percent[signs], "%", ""))
  x
}

# Number of lines above the table: empty rows and titles, i.e. rows with text in the
# first cell only, followed by rows with at least two filled cells.
title_rows <- function(cells) {
  if (nrow(cells) == 0 || ncol(cells) < 2) return(0)
  filled <- !is.na(cells) & cells != ""; n <- rowSums(filled)
  wide <- which(n >= 2)[1]
  if (is.na(wide) || wide == 1) return(0)
  above <- seq_len(wide - 1); below <- n[wide:length(n)]
  if (any(filled[above, -1]) || !all(is.na(as_number(cells[above, 1]))) || mean(below[below > 0] >= 2) < 0.5) 0 else wide - 1
}

# TRUE if the file has no column names, i.e. its first row looks like the rows below
# it: numbers over the number columns, and period names (2025-01, Q1, January) or
# numbered names over the text columns. Years (2024, 2025) and numbers in a row
# (101, 102, 103) can be column names; a first period that is much larger or smaller
# than the others is still data.
first_row_is_data <- function(first, df) {
  used <- !is_blank(first)
  if (!any(used) || nrow(df) == 0) return(FALSE)
  if (any(vapply(df[!used], function(x) any(!is_blank(x)), TRUE))) return(FALSE)     # a name is empty: a row of names
  first <- first[used]; df <- df[used]
  number <- vapply(df, is_number_column, TRUE); v <- as_number(first)
  if (!any(number) || anyNA(v[number])) return(FALSE)
  form <- function(x) gsub("[0-9]+", "9", gsub("[^0-9 ./-]+", "a", trimws(x)))
  same_form <- function(j) {
    if (inherits(df[[j]], c("Date", "POSIXt"))) return(!is.na(v[j]))
    f <- form(first[j])
    is_month(first[j]) || grepl("9", f) && mean(form(as_text(df[[j]])) == f, na.rm = TRUE) >= 0.8
  }
  if (!all(number)) return(all(vapply(which(!number), same_form, TRUE)))
  counts_on <- mapply(function(x, y) { z <- c(y, as_number(x)); !anyNA(z) && all(diff(z) == 1) }, df, v)      # 1, 2, 3, ...
  near <- mapply(function(x, y) { r <- range(as_number(x), na.rm = TRUE); y >= r[1] - diff(r) && y <= r[2] + diff(r) }, df, v)
  year <- all(v >= 1900 & v <= 2100 & v == round(v)); in_a_row <- length(v) > 1 && all(v == round(v)) && all(diff(v) == 1)
  if (any(counts_on)) TRUE else if (year && in_a_row) FALSE else if (year || in_a_row) all(near) else TRUE
}

# Gives every column a name of its own (empty: "Column 3", repeated: "Demand (2)") and
# drops empty rows and unnamed empty columns. names = NULL: the file has no names.
name_columns <- function(df, names = NULL) {
  no_names <- is.null(names)
  names <- if (no_names) rep("", ncol(df)) else ifelse(is.na(names), "", trimws(names))
  empty <- matrix(vapply(df, is_blank, logical(nrow(df))), nrow(df), ncol(df))
  keep <- names != "" | colSums(!empty) > 0
  # with a single column an empty cell is a missing value, not an empty row
  rows <- if (sum(keep) > 1) rowSums(!empty) > 0 else rep(TRUE, nrow(df))
  df <- df[rows, keep, drop = FALSE]; names <- names[keep]
  names[names == ""] <- paste("Column", which(names == ""))
  colnames(df) <- unique_names(names); rownames(df) <- NULL
  if (no_names) attr(df, "notes") <- "The file has no column names, so its first row was read as data."
  df
}

is_blank <- function(x) is.na(x) | trimws(as.character(x)) == ""

# "January", "January" -> "January", "January (2)"
unique_names <- function(x) {
  k <- stats::ave(seq_along(x), x, FUN = seq_along)
  make.unique(as.character(ifelse(k > 1, paste0(x, " (", k, ")"), x)), sep = " ")
}

# Numbers and dates as text: 100000 (not 1e+05), "2025-01-31".
as_text <- function(x) {
  if (inherits(x, "POSIXt") && any(as.numeric(x) %% 86400 != 0, na.rm = TRUE)) return(format(x, "%Y-%m-%d %H:%M"))
  if (inherits(x, c("Date", "POSIXt"))) return(format(as.Date(x)))
  if (is.numeric(x)) number_text(x) else as.character(x)
}
number_text <- function(x) {
  out <- format(x, trim = TRUE, scientific = FALSE, digits = 15, drop0trailing = TRUE)
  out[is.na(x)] <- NA
  out
}

# Month names in English and Turkish: "January", "Jan 25", "Ocak", "Oca.25"
is_month <- function(x) {
  x <- chartr("\u0130\u0131\u015e\u015f\u011e\u011f\u00dc\u00fc", "iissgguu", trimws(as.character(x)))      # Turkish letters
  grepl(paste0("^(jan(uary)?|feb(ruary)?|mar(ch|t)?|apr(il)?|may(is)?|june?|july?|aug(ust)?|sept?(ember)?|oct(ober)?|nov(ember)?|dec(ember)?|",
               "ocak?|sub(at)?|nis(an)?|haz(iran)?|tem(muz)?|agu(stos)?|eyl(ul)?|ekim?|kas(im)?|ara(lik)?)",
               "\\.?([ -]?[0-9]{2,4})?$"), x, ignore.case = TRUE)
}

# Turns text into numbers; a cell that is not a number becomes NA. Both ways of
# writing are read: 1,234.5 and 1.234,5; also 1 234, 25%, %25, $40 and 40 TL.
# `decimal`: the decimal sign expected in this file ("." or ","; NA = not known).
as_number <- function(x, decimal = NA) {
  if (is.numeric(x)) { x <- as.numeric(x); x[!is.finite(x)] <- NA; return(x) }
  x <- sub("\u2212", "-", gsub("[\u00a0\u202f]", " ", trimws(as.character(x))))      # other signs for a space and a minus
  x <- sub("^([+-]?)(%|\\$|\u20ac|\u00a3|\u20ba) ?", "\\1", x)
  x <- sub(" ?(%|\\$|\u20ac|\u00a3|\u20ba|TL|TRY|USD|EUR)$", "", x)
  x <- gsub("(?<=[0-9]) (?=[0-9]{3}([^0-9]|$))", "", x, perl = TRUE)
  decimal <- decimal_sign(x, decimal)
  dot <- number_form("[.]", ",", x); comma <- number_form(",", "[.]", x)
  comma_first <- comma$decimal & !comma$unclear | comma$unclear & decimal %in% "," | dot$thousands |
    dot$unclear & decimal %in% ","
  point_first <- !comma_first & (dot$decimal | comma$thousands | comma$unclear)
  x[comma_first] <- sub(",", ".", gsub(".", "", x[comma_first], fixed = TRUE), fixed = TRUE)
  x[point_first] <- gsub(",", "", x[point_first], fixed = TRUE)
  out <- rep(NA_real_, length(x))
  ok <- grepl("^[+-]?([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][+-]?[0-9]+)?$", x)
  out[ok] <- as.numeric(x[ok])
  out[!is.finite(out)] <- NA
  out
}

# "0.5, 0.3, 0.2" or "0,5; 0,3; 0,2" -> numbers
number_list <- function(text) as_number(strsplit(text, if (grepl(";", text)) ";" else ",")[[1]])

# How the numbers of a column use one of the two signs:
#   decimal    the sign can only be the decimal sign (12.5, 1,234.5, 0.125)
#   thousands  it can only separate thousands (1.234.567)
#   unclear    one sign and three digits (1.280): both are possible
number_form <- function(sign, other, x) {
  part <- function(...) grepl(paste0("^[+-]?", ..., "$"), x)
  unclear <- part("[1-9][0-9]{0,2}", sign, "[0-9]{3}")
  list(unclear = unclear,
       decimal = !unclear & part("([0-9]*|[0-9]{1,3}(", other, "[0-9]{3})+)", sign, "[0-9]*") & grepl("[0-9]", x),
       thousands = part("[0-9]{1,3}(", sign, "[0-9]{3}){2,}"))
}

# The decimal sign of a column: found from the numbers that can be read in one way
# only; otherwise `expected`. If that is not known either, 30.000 or 1,280 has a
# thousands separator, because a decimal number is not written with a 0 at its end.
# NA = the numbers can be read in two ways.
decimal_sign <- function(x, expected = NA) {
  dot <- number_form("[.]", ",", x); comma <- number_form(",", "[.]", x)
  point <- any(dot$decimal | comma$thousands); com <- any(comma$decimal | dot$thousands)
  if (point != com) return(if (point) "." else ",")
  if (!is.na(expected)) return(expected)
  zero <- grepl("0$", x)
  if (any(dot$unclear & zero)) "," else if (any(comma$unclear & zero)) "." else NA
}

# Tells how 1.280 was read if no other number of the column shows what the sign means.
unclear_note <- function(x, decimal = NA) {
  if (is.numeric(x)) return(NULL)
  i <- which(number_form("[.]", ",", x)$unclear | number_form(",", "[.]", x)$unclear)
  if (length(i) == 0 || identical(decimal_sign(x, "."), decimal_sign(x, ","))) return(NULL)
  paste0("'", x[i[1]], "' was read as ", number_text(as_number(x, decimal)[i[1]]), ".")
}

# TRUE for a column in which at least 80% of the filled cells are numbers.
is_number_column <- function(x) {
  v <- as_number(x)
  sum(!is.na(v)) >= 2 && sum(!is.na(v)) >= 0.8 * sum(!is_blank(x))
}

# Names of the columns that contain numbers. If fewer than `needed` are found, a column
# in which more than half of the cells are numbers is also taken: its text cells are
# reported later, one by one.
numeric_columns <- function(df, needed = 1) {
  found <- names(df)[vapply(df, is_number_column, TRUE)]
  if (length(found) >= needed) return(found)
  names(df)[vapply(df, function(x) { k <- sum(!is.na(as_number(x))); k >= 2 && k > 0.5 * sum(!is_blank(x)) }, TRUE)]
}

# Columns that hold period names / dates rather than demand:
# text or date columns, and numeric columns called e.g. "Period", "Month", "Date".
label_column_candidates <- function(df) {
  nums <- numeric_columns(df)
  named <- nums[grepl("^(period|date|time|t|month|week|year|quarter|day|ay|tarih|donem|hafta|yil)$",
                      tolower(trimws(nums)))]
  list(labels = c(setdiff(names(df), nums), named), series = setdiff(nums, named))
}

# A row with the sum or the average under the data is not a period.
is_total <- function(x) grepl("^((grand|genel) ?)?(total|toplam|sum|average|mean|ortalama)s?:?$", trimws(x), ignore.case = TRUE)

# The demand column that is chosen when a file is loaded: a column called demand
# (or sales) if there is one; working days are never taken when another column exists.
default_series <- function(cols) {
  named <- grep("demand|sales|talep", tolower(cols))
  if (length(named)) return(cols[named[1]])
  other <- cols[!grepl("(^|[^a-z])(days?|gun)([^a-z]|$)", tolower(cols))]
  tail(if (length(other)) other else cols, 1)
}

# The month (1-12) of an English or Turkish month name.
month_number <- function(x) {
  x <- chartr("\u0130\u0131\u015e\u015f\u011e\u011f\u00dc\u00fc", "iissgguu", trimws(as.character(x)))      # Turkish letters
  x <- tolower(substr(x, 1, 3))
  english <- match(x, c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec"))
  turkish <- match(x, c("oca", "sub", "mar", "nis", "may", "haz", "tem", "agu", "eyl", "eki", "kas", "ara"))
  ifelse(is.na(english), turkish, english)
}

# The first day of every period (as a number of days); NULL if the names are not dates of
# one form. Read are: 2025, 2025-1, 202501, 2025-Q1, 2025-W01, 2025-01-31, 01/2025, Q1 2025,
# Jan 2025, Ocak 25, 31.01.2025 and 01/31/2025.
period_dates <- function(names) {
  x <- trimws(as.character(names))
  if (length(x) == 0 || any(is_blank(x))) return(NULL)
  if (all(is_month(x) & grepl("[0-9]", x))) {              # Jan 25 -> 1/2025
    year <- gsub("[^0-9]", "", x)
    x <- paste0(month_number(x), "/", ifelse(nchar(year) == 2, paste0("20", year), year))
  }
  day <- function(y, m = 1, d = 1) as.numeric(as.Date(sprintf("%d-%d-%d", y, m, d), "%Y-%m-%d"))
  # the numbers inside the brackets of the pattern, one row per name
  read <- function(pattern) {
    m <- regmatches(x, regexec(pattern, x, ignore.case = TRUE, perl = TRUE))
    if (any(lengths(m) == 0)) return(NULL)
    m <- do.call(rbind, m)[, -1, drop = FALSE]; storage.mode(m) <- "integer"
    m
  }
  time <- "(?: +[0-9]{1,2}:[0-9:]+)?$"                     # a time after the date is not used
  out <- NULL
  if (!is.null(m <- read("^([0-9]{4})$"))) out <- day(m[, 1])
  else if (!is.null(m <- read("^([0-9]{4})[-/. ]([0-9]{1,2})$")) || !is.null(m <- read("^([0-9]{4})([0-9]{2})$"))) out <- day(m[, 1], m[, 2])
  else if (!is.null(m <- read("^([0-9]{4})[-/. ]?Q([1-4])$"))) out <- day(m[, 1], 3 * m[, 2] - 2L)
  else if (!is.null(m <- read("^Q([1-4])[-/. ]*([0-9]{4})$"))) out <- day(m[, 2], 3 * m[, 1] - 2L)
  else if (!is.null(m <- read("^([0-9]{4})[-/. ]?W([0-9]{1,2})$"))) out <- day(m[, 1]) + 7 * (m[, 2] - 1)
  else if (!is.null(m <- read("^([0-9]{1,2})[-/. ]([0-9]{4})$"))) out <- day(m[, 2], m[, 1])
  else if (!is.null(m <- read(paste0("^([0-9]{4})[-/.]([0-9]{1,2})[-/.]([0-9]{1,2})", time)))) out <- day(m[, 1], m[, 2], m[, 3])
  else if (!is.null(m <- read(paste0("^([0-9]{1,2})[-/.]([0-9]{1,2})[-/.]([0-9]{4})", time)))) {
    # 05.01.2025 or 01/05/2025: the reading in which all dates exist and are in order. If both
    # are possible (01/01, 02/01, 03/01), these are months and not days.
    ways <- Filter(function(w) !anyNA(w), list(day(m[, 3], m[, 2], m[, 1]), day(m[, 3], m[, 1], m[, 2])))
    ordered <- Filter(function(w) !is.unsorted(w), ways)
    if (length(ordered)) ways <- ordered
    gap <- vapply(ways, function(w) stats::median(abs(diff(w))), 0)
    if (length(ways)) out <- ways[[which.max(gap)]]
  }
  if (is.null(out) || anyNA(out)) NULL else out
}

# How the rows have to be sorted so that the oldest period is first (NULL: they stay as
# they are) and a note for the user.
time_order <- function(names) {
  date <- period_dates(names); n <- length(names)
  if (is.null(date)) {
    # names without a year (March, February, January or 3, 2, 1) can only be turned around
    k <- if (n >= 3 && all(is_month(names))) month_number(names)
         else if (n >= 3 && all(grepl("^(q|w|week|month|period|quarter)?[ .-]*[0-9]{1,3}$", names, ignore.case = TRUE))) as.numeric(gsub("[^0-9]", "", names))
    if (is.null(k) || !all(diff(k) == -1 | k[-n] == 1 & k[-1] %in% c(4, 12, 52, 53))) return(NULL)
    return(list(order = n:1, note = "The newest period was in the first row, so the rows were turned around: now the oldest one is first."))
  }
  twice <- anyDuplicated(date) > 0
  if (is.unsorted(date) && twice)
    return(list(note = "The periods are not in time order and some appear more than once: please check the data."))
  if (is.unsorted(date))
    return(list(order = order(date), note = "The periods were not in time order, so the rows were sorted from the oldest to the newest."))
  if (twice && !all(grepl("^ *[0-9]{4} *$", names))) return(list(note = "Some periods appear more than once: please check the data."))
  NULL
}

# Cleans the chosen column and records what was done in attr(, "notes"):
#   a "Total" row -> left out; dates that are not in time order -> sorted;
#   text cells -> treated as empty; empty rows at the start/end -> dropped;
#   empty cells inside the series -> linear interpolation; negative / zero values -> warning.
# The period names are kept in attr(, "labels").
clean_series <- function(raw, labels = NULL) {
  notes <- character(0)
  if (any(is_total(labels))) {
    notes <- c(notes, paste0("The row '", labels[is_total(labels)][1], "' is not a period and was left out."))
    raw <- raw[!is_total(labels)]; labels <- labels[!is_total(labels)]
  }
  time <- time_order(labels)
  notes <- c(notes, time$note)
  if (!is.null(time$order)) { raw <- raw[time$order]; labels <- labels[time$order] }
  v <- as_number(raw)
  txt <- trimws(as.character(raw))
  bad_text <- sum(!is.na(raw) & !is.na(txt) & txt != "" & is.na(v))
  if (bad_text > 0) notes <- c(notes, paste(bad_text, "cell(s) contain text and were treated as empty."))
  if (!is.numeric(raw)) notes <- c(notes, unclear_note(txt))
  ok <- which(!is.na(v))
  validate(need(length(ok) >= 3, "The series needs at least 3 numbers."),
           need(length(v) <= 5000, "The series is too long: at most 5,000 periods can be used."),
           need(all(abs(v[ok]) <= largest_number), "The series contains a number that is too large."))
  keep <- min(ok):max(ok)
  dropped <- length(v) - length(keep)
  if (dropped > 0) notes <- c(notes, paste(dropped, "empty row(s) at the start or end were ignored."))
  v <- v[keep]
  if (!is.null(labels)) {
    labels <- labels[keep]
    labels[is_blank(labels)] <- which(is_blank(labels))      # a period without a name gets its number
  }
  gaps <- which(is.na(v))
  if (length(gaps) > 0) {
    v[gaps] <- stats::approx(seq_along(v), v, xout = gaps)$y
    where <- if (!is.null(labels)) labels[gaps] else gaps
    notes <- c(notes, paste0(count_text(length(gaps), "empty cell"), " inside the series ", if (length(gaps) == 1) "was" else "were", " filled by linear interpolation (",
                             paste(head(where, 5), collapse = ", "), if (length(gaps) > 5) ", ..." else "", ")."))
  }
  if (any(v < 0)) notes <- c(notes, paste(count_text(sum(v < 0), "negative value"), "- please check the data."))
  if (any(v == 0)) notes <- c(notes, paste0(count_text(sum(v == 0), "zero value"), if (sum(v == 0) == 1) ": this period is" else ": these periods are", " left out of MAPE."))
  attr(v, "labels") <- labels
  attr(v, "notes") <- notes
  v
}

# Name of period t (t > n: "+1", "+2", ... for future periods).
period_label <- function(d, t) {
  n <- length(d); lab <- attr(d, "labels")
  ifelse(t > n, paste0("+", t - n),
         if (is.null(lab)) as.character(t) else as.character(lab[pmin(t, n)]))
}

# Season length N guessed from the period names:
#   "2023-01", "01/2023", "202301", month names -> 12 (monthly)
#   "Q1", "2021-Q1", "Q3-2024"               -> 4  (quarterly)
#   "W01", "Week 5", "2024-W10"              -> 52 (weekly)
#   real dates: the usual gap between dates  -> 12 / 4 / 52 / 7 (daily)
# Returns NA when nothing is recognised.
detect_season_length <- function(d) {
  lab <- attr(d, "labels")
  if (is.null(lab)) return(NA_real_)
  lab <- trimws(as.character(lab)); lab <- lab[!is.na(lab) & nzchar(lab)]
  if (length(lab) < 3) return(NA_real_)
  most <- function(pattern) mean(grepl(pattern, lab, ignore.case = TRUE, perl = TRUE)) >= 0.8
  if (most("^\\d{4}[-/.]\\d{1,2}$|^\\d{1,2}[-/.]\\d{4}$|^(19|20)\\d{2}(0[1-9]|1[0-2])$") || mean(is_month(lab)) >= 0.8) return(12)
  if (most("(^|[^a-z])q[1-4]([^0-9]|$)")) return(4)
  if (most("^w(eek)?[ -]?\\d{1,2}$|\\d{4}[-/ ]?w\\d{1,2}$")) return(52)
  dates <- period_dates(lab)
  if (!is.null(dates)) {
    gap <- stats::median(diff(sort(dates)))
    if (gap >= 27 && gap <= 32) return(12)
    if (gap >= 88 && gap <= 93) return(4)
    if (gap >= 6 && gap <= 8) return(52)
    if (gap == 1) return(7)
  }
  NA_real_
}

# Sets the module's N input when the data has a recognisable frequency and
# contains at least two full seasons; tells the user with a notification.
auto_season_length <- function(session, d, current) {
  N <- detect_season_length(d)
  if (is.na(N) || length(d) < 2 * N) return(invisible(NULL))
  if (!is.null(current) && !is.na(current) && current == N) return(invisible(NULL))
  updateNumericInput(session, "N", value = N)
  kind <- c(`12` = "Monthly", `4` = "Quarterly", `52` = "Weekly", `7` = "Daily")[[as.character(N)]]
  showNotification(paste0(kind, " data detected: season length N set to ", N, "."), type = "message")
  invisible(N)
}

# Does this for every new series. A typed N stays if only the period names change.
auto_season_observe <- function(input, session, demand) {
  on_change(function() list(as.numeric(demand()), detect_season_length(demand())),
            function(new) auto_season_length(session, demand(), input$N))
}

# An empty Excel file in the right format.
write_input_template <- function(file) {
  writexl::write_xlsx(list(
    Data = data.frame(Period = c("2025-01", "2025-02", "2025-03"),
                      Demand = c(NA_real_, NA_real_, NA_real_)),
    Instructions = data.frame(Instructions = c(
      "One row per period, oldest first.",
      "Column 'Period': period name or date (optional, used on the charts).",
      "Then one numeric column per series (e.g. one per product).",
      "Empty cells inside a series are filled by interpolation; text cells are ignored."))),
    file)
}

# Screen part: file upload + column choice + data check (a small module of its own).
series_input_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fileInput(ns("file"), "Upload or drop a file (.xlsx, .xls or .csv)",
              accept = c(".xlsx", ".xls", ".csv")),
    div(class = "data-actions", example_button(ns),
        downloadLink(ns("template"), "Empty Excel template", class = "template-link")),
    selectInput(ns("dataset"), "Or from the library", choices = c("(none loaded yet)" = "")),
    selectInput(ns("column"), "Demand column", choices = NULL),
    selectInput(ns("label_col"), "Period names", choices = c("(none)" = "")),
    uiOutput(ns("check"))
  )
}

# Returns a reactive with the cleaned demand vector of the chosen column
# (period names in attr(, "labels"), data notes in attr(, "notes")).
# `example_column`: the column chosen when the example data is loaded;
# `example_data`: the function that returns the example data of this tab.
series_input_server <- function(id, example_column = "Seasonal", example_data = example_forecast_data) {
  moduleServer(id, function(input, output, session) {
    data <- reactiveVal(NULL)
    preferred <- reactiveVal(NULL)
    lib <- data_library(session)
    broadcast <- library_broadcast(session)

    # a file uploaded here goes into the library (all its sheets) and is selected
    observeEvent(input$file, {
      res <- tryCatch(library_add_files(session, input$file), error = function(e) e)
      if (inherits(res, "error") || length(res$added) == 0) {
        showNotification(library_problem(res), type = "error")
        return()
      }
      preferred(NULL)
      data(lib()[[res$added[1]]])
      # after the flush: by then the list has been updated by the observer of lib() below
      session$onFlushed(function() updateSelectInput(session, "dataset", selected = res$added[1]))
    })
    observeEvent(input$example, {
      preferred(example_column)
      data(example_data())
      updateSelectInput(session, "dataset", selected = "")
    })

    # the library list follows the library
    observeEvent(lib(), {
      nms <- names(lib())
      sel <- if (isTruthy(input$dataset) && input$dataset %in% nms) input$dataset else ""
      updateSelectInput(session, "dataset",
                        choices = c(if (length(nms)) c("(choose data)" = "") else c("(none loaded yet)" = ""), nms),
                        selected = sel)
    })
    observeEvent(input$dataset, {
      req(input$dataset, input$dataset %in% names(lib()))
      preferred(NULL)
      data(lib()[[input$dataset]])
    })
    # "Send to a method" from the Data Library (only if this tab is the target)
    send <- library_send(session)
    my_prefix <- session$ns("")                       # e.g. "holt-data-"
    observeEvent(send(), {
      s <- send()
      req(s$name %in% names(lib()), startsWith(my_prefix, paste0(s$target, "-")))
      preferred(s$column)
      updateSelectInput(session, "dataset", selected = s$name)
      data(NULL); data(lib()[[s$name]])
    }, ignoreInit = TRUE)

    # "Use in every forecasting tab" from the Data Library
    observeEvent(broadcast(), {
      b <- broadcast()
      req(b$name %in% names(lib()))
      updateSelectInput(session, "dataset", selected = b$name)
      data(lib()[[b$name]])
    }, ignoreInit = TRUE)

    observeEvent(data(), {
      cand <- label_column_candidates(data())
      cols <- cand$series
      sel <- if (!is.null(preferred()) && preferred() %in% cols) preferred() else default_series(cols)
      updateSelectInput(session, "column", choices = cols, selected = sel)
      updateSelectInput(session, "label_col", choices = c("(none)" = "", cand$labels),
                        selected = if (length(cand$labels)) cand$labels[1] else "")
    })

    series <- reactive({
      req(data())
      validate(need(length(label_column_candidates(data())$series) > 0,
                    "This file has no demand column: at least one column with 3 or more numbers is needed."))
      req(input$column, input$column %in% names(data()))
      df <- data()
      lab <- if (isTruthy(input$label_col) && input$label_col %in% names(df)) as_text(df[[input$label_col]]) else NULL
      d <- clean_series(df[[input$column]], lab)
      attr(d, "notes") <- c(attr(df, "notes"), attr(d, "notes"))
      d
    })

    output$check <- renderUI({
      d <- tryCatch(series(), error = function(e) NULL)
      if (is.null(d)) return(NULL)
      n <- length(d)
      notes <- attr(d, "notes")
      div(class = if (length(notes)) "data-check warn" else "data-check",
          div(icon(if (length(notes)) "triangle-exclamation" else "circle-check"),
              paste0(" ", n, " periods loaded (", period_label(d, 1), " - ", period_label(d, n), ")")),
          if (length(notes)) tags$ul(lapply(notes, tags$li)))
    })

    output$template <- downloadHandler(
      filename = function() "forecast_input_template.xlsx",
      content = write_input_template)

    series
  })
}


# ---------------------------------------------------------------------
# 2) ERROR MEASURES AND PARAMETER SEARCH
# ---------------------------------------------------------------------

# MAD, MSE and MAPE over the given periods (periods without a forecast, NA, are skipped).
# NA if a forecast could not be calculated (NaN or Inf: a division by 0).
forecast_errors <- function(d, F, periods) {
  periods <- periods[periods >= 1 & periods <= length(d)]
  failed <- any(is.nan(F[periods]) | is.infinite(F[periods]))
  periods <- periods[!is.na(F[periods])]
  if (length(periods) == 0 || failed) return(c(MAD = NA, MSE = NA, MAPE = NA))
  e  <- F[periods] - d[periods]
  nz <- d[periods] != 0
  c(MAD  = mean(abs(e)),
    MSE  = mean(e^2),
    MAPE = if (any(nz)) mean(abs(e[nz] / d[periods][nz])) * 100 else NA)
}

# Tries every row of `grid` (a data frame of parameter values).
# `evaluate` takes one row (named vector) and returns c(MAD, MSE, MAPE).
# The result is sorted so that the best row (by `criterion`) is first.
search_parameters <- function(grid, evaluate, criterion) {
  errs <- t(apply(grid, 1, function(p) evaluate(p)))
  out <- cbind(grid, as.data.frame(errs))
  validate(need(any(!is.na(out[[criterion]])),
                paste0(criterion, " cannot be calculated for this data",
                       if (criterion == "MAPE") " (the demand is 0 in every evaluated period). Choose MAD or MSE." else ".")))
  out <- out[order(out[[criterion]]), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Search for smoothing constants in (0, 1]:
# first a coarse grid, then a fine grid (step 0.01) around the best point.
search_smoothing_constants <- function(names, evaluate, criterion, coarse = 0.05) {
  coarse_grid <- expand.grid(setNames(rep(list(seq(coarse, 1, by = coarse)),
                                          length(names)), names))
  first <- search_parameters(coarse_grid, evaluate, criterion)
  ranges <- lapply(names, function(nm) {
    v <- first[1, nm]
    unique(round(seq(max(0.01, v - coarse), min(1, v + coarse), by = 0.01), 2))
  })
  fine_grid <- expand.grid(setNames(ranges, names))
  search_parameters(fine_grid, evaluate, criterion)
}

# Initial level and slope from a regression line D_t = a + b t  (t = 1..n).
# S0 = a (the line's value at t = 0), G0 = b.
regression_start <- function(d) {
  t <- seq_along(d)
  fit <- stats::lm(d ~ t)
  c(level = unname(stats::coef(fit)[1]), slope = unname(stats::coef(fit)[2]))
}

# Position of period t inside a season of length N  (1, 2, ..., N).
season_position <- function(t, N) ((t - 1) %% N) + 1


# ---------------------------------------------------------------------
# 3) SMALL SCREEN PIECES USED BY THE MODULES
# ---------------------------------------------------------------------

# "Enter manually" / "Search for the best values" choice.
parameter_mode_ui <- function(ns, manual, auto = NULL,
                              criteria = c("MAD", "MSE", "MAPE")) {
  tagList(
    radioButtons(ns("mode"), "Parameters",
                 choices = c("Enter manually" = "manual",
                             "Search for the best values" = "auto")),
    conditionalPanel("input.mode == 'manual'", ns = ns, manual),
    conditionalPanel("input.mode == 'auto'", ns = ns, auto,
                     selectInput(ns("criterion"), "Best values by",
                                 choices = criteria))
  )
}

# Initial values: from a regression line, or typed by the user.
initial_values_ui <- function(ns, slope = TRUE) {
  tagList(
    radioButtons(ns("init"), "Initial values",
                 choices = c("Fit a regression line to the data" = "regression",
                             "Enter manually" = "manual")),
    conditionalPanel("input.init == 'manual'", ns = ns,
      numericInput(ns("S0"), "Initial level S0", value = 0),
      if (slope) numericInput(ns("G0"), "Initial slope G0", value = 0)
    )
  )
}

# Returns c(level, slope) according to the user's choice.
initial_values <- function(input, d, slope = TRUE) {
  if (!identical(input$init, "manual")) return(regression_start(d))
  typed <- function(x, label) {
    validate(need(length(x) == 1 && !is.na(x), paste(label, "is missing.")))
    validate(need(abs(x) <= largest_number, paste(label, "is too large.")))
    x
  }
  c(level = typed(input$S0, "The initial level S0"), slope = if (slope) typed(input$G0, "The initial slope G0") else 0)
}

# Smoothing constants typed by the user, e.g. names = c("alpha", "beta").
smoothing_constants <- function(input, names) vapply(names, function(nm) {
  x <- input[[nm]]
  validate(need(length(x) == 1 && !is.na(x), paste(nm, "is missing.")))
  validate(need(x > 0 && x <= 1, paste(nm, "must be larger than 0 and at most 1.")))
  as.numeric(x)
}, numeric(1))

# When new data arrives, put the regression values into the manual boxes
# as a starting suggestion.
suggest_initial_values <- function(session, d) {
  st <- regression_start(d)
  updateNumericInput(session, "S0", value = round(st[["level"]], 3))
  updateNumericInput(session, "G0", value = round(st[["slope"]], 3))
}

horizon_ui <- function(ns, value = 4) {
  numericInput(ns("h"), "Future periods",
               value = value, min = 1, step = 1)
}

# Larger numbers are typing errors; they would only lead to results without a meaning.
largest_number <- 1e12

# One whole number inside its limits; anything else gives a warning.
check_whole <- function(x, label, min, max) {
  validate(need(length(x) == 1 && !is.na(x), paste0(label, " is missing.")))
  validate(need(x == round(x) && x >= min && x <= max,
                paste0(label, " must be a whole number between ", min, " and ", max, ".")))
  as.integer(x)
}

# The season length N; the n observations must cover the given number of seasons.
season_length <- function(input, n, seasons) {
  N <- check_whole(input$N, "The season length N", 2, 366)
  validate(need(n >= seasons * N, paste0("With N = ", N, " at least ", seasons * N, " observations are needed (",
                                         c("one complete season", "two complete seasons")[seasons], "); this series has ", n, ".")))
  N
}

horizon <- function(input) {
  check_whole(input$h, "The number of future periods", 1, 200)
}

# Hold-out test: the last k periods are hidden, the method is fitted again on the
# remaining periods (including its parameter search) and its forecasts for the
# hidden periods are compared with what really happened.
holdout_ui <- function(ns) {
  numericInput(ns("test"), "Hold-out periods", value = 0, min = 0, step = 1)
}

holdout_k <- function(input) {
  k <- input$test
  if (is.null(k) || is.na(k)) 0L else check_whole(k, "The number of hold-out periods", 0, 1000)
}

# `compute(d, h)` is the module's whole calculation; adds r$test.
add_holdout <- function(r, input, compute) {
  k <- holdout_k(input)
  if (k == 0) return(r)
  d <- r$d; n <- length(d)
  if (n - k < 4) {
    r$test <- list(message = "Too many hold-out periods: at least 4 periods must remain for fitting.")
    return(r)
  }
  fc <- tryCatch(compute(as.numeric(d[1:(n - k)]), k)$future, error = function(e) e)
  if (inherits(fc, "error")) {
    r$test <- list(message = paste("The method could not be fitted on the first", n - k, "periods.",
                                 if (inherits(fc, "validation")) conditionMessage(fc)))
    return(r)
  }
  actual <- as.numeric(d[(n - k + 1):n])
  e <- fc - actual; nz <- actual != 0
  r$test <- list(k = k, periods = (n - k + 1):n, actual = actual, forecast = fc,
                 errors = c(MAD = mean(abs(e)), MSE = mean(e^2),
                            MAPE = if (any(nz)) mean(abs(e[nz] / actual[nz])) * 100 else NA))
  r
}


# ---------------------------------------------------------------------
# 4) COMMON OUTPUTS
# ---------------------------------------------------------------------
# Every module builds a "result" list and passes it to
# render_forecast_results(). The list has:
#   method   text, e.g. "Holt (alpha = 0.2, beta = 0.1)"
#   d        demand, length n
#   fitted   one-step forecasts F_1..F_n (NA where no forecast exists)
#   future   forecasts for n+1 .. n+h
#   periods  periods used for MAD / MSE / MAPE
#   params   data frame with the parameter values used        (optional)
#   detail   data frame with n rows of extra columns (S_t, ...)  (optional)
#   future_lower / future_upper  prediction interval             (optional)
#   search   data frame of the parameter search                  (optional)
#   note     text shown under the forecast plot                  (optional)

# `extra`: module-specific outputs shown right below the forecast plot.
forecast_results_ui <- function(ns, extra = NULL) {
  tagList(
    stage(class = "stage-forecast",
      title = textOutput(ns("headline"), inline = TRUE),
      kpis = uiOutput(ns("kpis")),
      plot = plotOutput(ns("forecast_plot"), height = "340px"),
      note = textOutput(ns("test_note"), inline = TRUE)
    ),
    div(class = "result-tables",
      div(h4("Future forecasts"), tableOutput(ns("future_table"))),
      div(h4("Error measures"), tableOutput(ns("error_table"))),
      div(h4("Parameters used"), tableOutput(ns("param_table")))
    ),
    extra,
    h4(textOutput(ns("test_title"))),
    tableOutput(ns("test_table")),
    h4(textOutput(ns("search_title"))),
    tableOutput(ns("search_table")),
    div(class = "table-head", h4("Calculations by period"),
        downloadButton(ns("download"), "Download Excel", class = "btn-sm btn-outline-secondary")),
    tableOutput(ns("period_table"))
  )
}

# x axis with period names when they exist.
axis_periods <- function(d, h) {
  n <- length(d)
  if (is.null(attr(d, "labels"))) {
    at <- pretty(c(1, n + h)); at <- at[at >= 1 & at <= n + h]
    bottom_axis(at, period_label(d, at))
  } else {
    at <- seq(1, n, by = max(1, ceiling(n / 7)))
    bottom_axis(at, period_label(d, at), cex = 0.78)
  }
}

# Decimals of the results: `least`, or more if the demand is so small (0.004) that its
# first three digits would not be shown.
decimals <- function(d, least = 2) {
  size <- mean(abs(d), na.rm = TRUE)
  if (is.finite(size) && size > 0) max(least, 2 - floor(log10(size))) else least
}
# The same for squared errors: they are much smaller if the demand is small.
decimals_mse <- function(d, least = 2) { k <- decimals(d); if (k > 2) max(least, 2 * k) else least }

render_forecast_results <- function(output, result) {

  output$headline <- renderText(result()$method)

  output$kpis <- renderUI({
    r <- tryCatch(result(), error = function(e) e)
    if (inherits(r, "error")) {
      if (nzchar(conditionMessage(r))) return(warning_box(r))
      return(empty_state("Drop an Excel or .csv file here to see the forecasts",
                         "or click to choose a file - or use 'Load example data'."))
    }
    err <- forecast_errors(r$d, r$fitted, r$periods)
    tst <- if (!is.null(r$test$errors)) r$test$errors else NULL
    percent <- function(x) if (is.na(x)) "-" else paste(fmt_num(x), "%")
    sub <- function(m) if (is.null(tst)) "in-sample" else
      tagList("in-sample", span(class = "test", paste0("test: ", if (m == "MAPE") percent(tst[[m]]) else fmt_num(tst[[m]], if (m == "MSE") decimals_mse(r$d) else decimals(r$d)))))
    div(class = "kpi-row",
        kpi_tile("Next-period forecast", fmt_num(r$future[1], decimals(r$d)),
                 paste("Period", period_label(r$d, length(r$d) + 1))),
        kpi_tile("MAD", fmt_num(err[["MAD"]], decimals(r$d)), sub("MAD")),
        kpi_tile("MSE", fmt_num(err[["MSE"]], decimals_mse(r$d)), sub("MSE")),
        kpi_tile("MAPE", percent(err[["MAPE"]]), sub("MAPE")))
  })

  output$forecast_plot <- renderPlot(on_stage({
    r <- result()
    n <- length(r$d); h <- length(r$future)
    cols <- app_colors
    yr <- range(c(r$d, r$fitted, r$future, r$future_lower, r$future_upper, r$test$forecast),
                na.rm = TRUE)
    yr <- yr + c(-0.10, 0.22) * diff(yr)               # room for the legend and area labels
    plot_setup()
    plot_frame(c(1, n + h), yr, xlab = "Period", ylab = "Demand", xaxt = "n")
    axis_periods(r$d, h)
    big <- diff(yr)
    rect(n + 0.5, yr[1] - big, n + h + 1, yr[2] + big, col = app_colors$band_future, border = NA)   # future
    if (!is.null(r$test$forecast)) {
      rect(min(r$test$periods) - 0.5, yr[1] - big, n + 0.5, yr[2] + big,
           col = app_colors$band_test, border = NA)                                                # hold-out
    }
    abline(h = pretty(yr), col = cols$grid)
    if (!is.null(r$future_lower)) {
      polygon(c((n + 1):(n + h), (n + h):(n + 1)), c(r$future_lower, rev(r$future_upper)),
              col = adjustcolor(cols$series[2], 0.15), border = NA)
    }
    lines(1:n, r$d, col = cols$ink_2, lwd = 2)
    points(1:n, r$d, pch = 16, col = cols$ink_2, cex = 0.9)
    lines(1:n, r$fitted, col = cols$series[1], lwd = 2, lty = 2)
    lines(c(n, (n + 1):(n + h)), c(r$fitted[n], r$future), col = cols$series[2], lwd = 2.5)
    points((n + 1):(n + h), r$future, pch = 21, bg = cols$series[2], col = app_colors$plot_bg,
           cex = 1.5, lwd = 1.5)
    labs <- c("Actual demand", "One-step forecast", "Future forecast")
    lc <- c(cols$ink_2, cols$series[1], cols$series[2]); lt <- c(1, 2, 1)
    # names of the colored areas; a narrow area gets its name further left
    x_future <- min(n + 0.6, par("usr")[2] - strwidth("Forecast ", cex = 0.8))
    if (!is.null(r$test$forecast)) {
      lines(r$test$periods, r$test$forecast, col = cols$series[3], lwd = 2.5)
      points(r$test$periods, r$test$forecast, pch = 21, bg = cols$series[3], col = app_colors$plot_bg, cex = 1.3)
      x_test <- min(min(r$test$periods) - 0.4, x_future - strwidth("Test  ", cex = 0.8))
      text(x_test, yr[1], "Test", adj = c(0, 0), cex = 0.8, col = cols$ink_2)
      labs <- c(labs, "Hold-out forecast"); lc <- c(lc, cols$series[3]); lt <- c(lt, 1)
    }
    text(x_future, yr[1], "Forecast", adj = c(0, 0), cex = 0.8, col = cols$ink_2)
    plot_legend(labs, lc, lty = lt)
  }), bg = app_colors$plot_bg, res = 96, execOnResize = TRUE)

  output$test_note <- renderText({
    t <- result()$test
    test <- if (is.null(t)) NULL else if (!is.null(t[["message"]])) t[["message"]] else
      paste0("Hold-out test: the method was fitted on the first ", min(t$periods) - 1,
             " periods only and forecast the last ", t$k, " (green area).")
    paste(c(result()$note, test), collapse = " ")
  })

  output$error_table <- renderTable({
    r <- result()
    err <- forecast_errors(r$d, r$fitted, r$periods)
    show <- function(e) ifelse(is.na(e), "-", mapply(formatC, unname(e), digits = c(decimals(r$d), decimals_mse(r$d), 2), format = "f"))
    out <- data.frame(Measure = c("MAD", "MSE", "MAPE (%)"),
                      "In-sample" = show(err),
                      "Periods" = paste0(period_label(r$d, min(r$periods)), " - ",
                                         period_label(r$d, max(r$periods))),
                      check.names = FALSE)
    if (!is.null(r$test$errors)) out[[paste0("Test (last ", r$test$k, ")")]] <- show(r$test$errors)
    out
  }, align = function() if (is.null(result()$test$errors)) "lrl" else "lrlr")

  output$param_table <- renderTable({
    r <- result()
    r$params
  }, digits = function() decimals(result()$d, 4))

  output$test_title <- renderText({
    t <- result()$test
    if (is.null(t$errors)) "" else paste("Hold-out test: last", if (t$k == 1) "period" else count_text(t$k, "period"))
  })

  output$test_table <- renderTable({
    t <- result()$test
    if (is.null(t$errors)) return(NULL)
    forecast_test_table(result())
  }, digits = function() decimals(result()$d, 3))

  output$search_title <- renderText({
    if (is.null(result()$search)) "" else "Parameter search (best 10)"
  })

  output$search_table <- renderTable({
    s <- result()$search
    if (is.null(s)) return(NULL)
    head(s, 10)
  }, digits = function() decimals_mse(result()$d, 3), na = "-")

  output$future_table <- renderTable(forecast_future_table(result()), digits = function() decimals(result()$d))

  output$period_table <- renderTable(forecast_period_table(result()), digits = function() decimals(result()$d), na = "")

  output$download <- downloadHandler(
    filename = function() paste0(gsub("[^A-Za-z0-9]+", "_", result()$method), ".xlsx"),
    content = function(file) {
      r <- result()
      err <- forecast_errors(r$d, r$fitted, r$periods)
      k <- c(decimals(r$d, 4), decimals_mse(r$d, 4), 4)
      summary <- data.frame(Item = c("Method", "MAD (in-sample)", "MSE (in-sample)", "MAPE % (in-sample)",
                                     "Next-period forecast"),
                            Value = c(r$method, number_text(round(unname(err), k)), number_text(round(r$future[1], k[1]))))
      if (!is.null(r$test$errors)) {
        summary <- rbind(summary, data.frame(
          Item = paste0(c("MAD", "MSE", "MAPE %"), " (test, last ", r$test$k, ")"),
          Value = number_text(round(unname(r$test$errors), k))))
      }
      sheets <- list(Summary = summary,
                     Parameters = if (is.null(r$params)) data.frame() else r$params,
                     Future = forecast_future_table(r),
                     Calculations = forecast_period_table(r))
      if (!is.null(r$test$errors)) sheets$`Hold-out test` <- forecast_test_table(r)
      if (!is.null(r$search)) sheets$`Parameter search` <- r$search
      writexl::write_xlsx(sheets, file)
    })
}

# Period-by-period table (screen and download).
forecast_period_table <- function(r) {
  n <- length(r$d); k <- decimals(r$d, 3)
  out <- data.frame(Period = 1:n, check.names = FALSE)
  if (!is.null(attr(r$d, "labels"))) out$Name <- attr(r$d, "labels")
  out <- cbind(out, data.frame("Demand D_t" = as.numeric(r$d),
                               "Forecast F_t" = round(r$fitted, k) + 0,       # + 0: shows 0 instead of -0
                               "Error e_t = F_t - D_t" = round(r$fitted - as.numeric(r$d), k) + 0,
                               check.names = FALSE))
  if (!is.null(r$detail)) out <- cbind(out, round(r$detail, max(k, 4)) + 0)
  out
}

forecast_future_table <- function(r) {
  n <- length(r$d); h <- length(r$future); k <- decimals(r$d, 3)
  out <- data.frame(Period = period_label(r$d, (n + 1):(n + h)), Forecast = round(r$future, k) + 0)
  if (!is.null(r$future_lower)) {
    out[["Lower 95%"]] <- round(r$future_lower, k) + 0
    out[["Upper 95%"]] <- round(r$future_upper, k) + 0
  }
  out
}

forecast_test_table <- function(r) {
  t <- r$test
  data.frame(Period = period_label(r$d, t$periods), Actual = t$actual,
             "Hold-out forecast" = t$forecast, Error = t$forecast - t$actual,
             check.names = FALSE)
}

# A complete page for a forecasting method:
# data input and the module's own controls on top, the results below.
forecast_page <- function(ns, explanation, ..., extra = NULL) {
  tool_page(cols = c(1.75, 1.35, 0.62), formula = explanation,
    settings = list(
      set_card("Data", class = "set-data", series_input_ui(ns("data"))),
      set_card("Method", ...),
      set_card("Forecast", horizon_ui(ns), holdout_ui(ns))
    ),
    forecast_results_ui(ns, extra)
  )
}
