#' Compare R results with an Alteryx CSV export
#'
#' Checks whether a table that you made in R is the same as a table that
#' Alteryx saved as a CSV file. Use it to test a converted workflow: export the
#' result from Alteryx with an Output Data tool, run the R script, and compare.
#'
#' @section How values are compared:
#' A CSV file holds only text, so each column is read as the type that the same
#' column has in `r_output`:
#'
#' * Numbers are equal when they differ by no more than `tolerance`.
#' * Dates and date-times must match exactly. Midnight and a date without a time
#'   count as the same.
#' * `True`, `False`, `1`, `0` and `-1` are read as logical values.
#' * Text must match exactly, including upper and lower case.
#' * A missing value and an empty text count as the same, because a CSV file
#'   does not show the difference.
#'
#' @param r_output A data frame, tibble or data.table from R.
#' @param alteryx_csv Path to the CSV file from Alteryx.
#' @param ignore_row_order With `TRUE`, the default, both tables are sorted
#'   before they are compared, because the row order often has no meaning. With
#'   `FALSE`, row 1 is compared with row 1, and so on.
#' @param by Names of columns that identify a row, such as an ID. If given, rows
#'   are paired by these columns. This gives the clearest report when tables
#'   differ. It takes the place of `ignore_row_order`.
#' @param tolerance The largest difference between two numbers that still counts
#'   as equal.
#' @param check_types With `TRUE`, also report columns whose values in the CSV
#'   file look like another type than the R column. An example is a text column
#'   in R that has only numbers in the file.
#' @param delim The character that separates columns in the file.
#' @param encoding The encoding of the file. Alteryx often writes `"latin1"`.
#'
#' @return An object of class `yxmd_comparison`, which is a list with:
#' \describe{
#'   \item{equal}{`TRUE` when no difference was found.}
#'   \item{rows}{The number of rows in R and in the file.}
#'   \item{only_in_r, only_in_alteryx}{Names of columns that only one side has.}
#'   \item{columns}{A data frame with the number of differences per column.}
#'   \item{differences}{A data frame with one row per different value: `row`,
#'     `column`, `r` and `alteryx`. `row` is the position after the rows were
#'     sorted or paired.}
#'   \item{unmatched}{Only with `by`: the keys that only one side has.}
#'   \item{type_differences}{Only with `check_types`: columns that look like
#'     another type in the file.}
#' }
#' @export
#' @examples
#' # A result in R, and the same data as Alteryx might export it
#' result <- data.frame(Region = c("North", "South"), Total = c(120.5, 80))
#' csv <- tempfile(fileext = ".csv")
#' writeLines(c("Region,Total", "South,80", "North,120.50"), csv)
#'
#' yxmd_compare(result, csv)
#'
#' # Now with a difference, paired by region
#' result$Total[1] <- 121
#' check <- yxmd_compare(result, csv, by = "Region")
#' check
#' check$differences
#'
#' # Allow for rounding
#' yxmd_compare(result, csv, tolerance = 0.5)$equal
yxmd_compare <- function(r_output, alteryx_csv, ignore_row_order = TRUE,
                         by = NULL, tolerance = 1e-8, check_types = FALSE,
                         delim = ",", encoding = "UTF-8") {
  if (!is.data.frame(r_output)) {
    stop("`r_output` must be a data frame.", call. = FALSE)
  }
  if (!is.character(alteryx_csv) || length(alteryx_csv) != 1L || !file.exists(alteryx_csv)) {
    stop("`alteryx_csv` must be the path to an existing file.", call. = FALSE)
  }
  check_flag(ignore_row_order, "ignore_row_order")
  check_flag(check_types, "check_types")
  if (!is.numeric(tolerance) || length(tolerance) != 1L || is.na(tolerance) || tolerance < 0) {
    stop("`tolerance` must be a single number of 0 or more.", call. = FALSE)
  }

  r_data <- as.data.frame(r_output, stringsAsFactors = FALSE)
  file_data <- utils::read.csv(
    alteryx_csv,
    sep = delim, colClasses = "character", check.names = FALSE,
    na.strings = character(), fileEncoding = csv_encoding(encoding), strip.white = FALSE
  )
  shared <- intersect(names(r_data), names(file_data))
  lost <- setdiff(by, shared)
  if (length(lost) > 0L) {
    stop("`by` must name columns that both tables have. Not found: ", paste(lost, collapse = ", "), call. = FALSE)
  }
  out <- list(
    equal = FALSE,
    rows = c(r = nrow(r_data), alteryx = nrow(file_data)),
    only_in_r = setdiff(names(r_data), shared),
    only_in_alteryx = setdiff(names(file_data), shared)
  )

  text <- file_data[shared]
  r_data <- r_data[shared]
  types <- vapply(r_data, compare_type, "")
  r_data[] <- Map(normalise, r_data, types)
  file_data <- text
  file_data[] <- Map(normalise, text, types)

  if (!is.null(by)) {
    paired <- pair_rows(r_data, file_data, by)
    out$unmatched <- paired$unmatched
    r_rows <- paired$r
    file_rows <- paired$file
  } else if (ignore_row_order && length(shared) > 0L) {
    r_rows <- sort_rows(r_data, types, tolerance)
    file_rows <- sort_rows(file_data, types, tolerance)
  } else {
    r_rows <- seq_len(nrow(r_data))
    file_rows <- seq_len(nrow(file_data))
  }
  n <- min(length(r_rows), length(file_rows))
  r_rows <- r_rows[seq_len(n)]
  file_rows <- file_rows[seq_len(n)]

  found <- lapply(shared, function(name) {
    a <- r_data[[name]][r_rows]
    b <- file_data[[name]][file_rows]
    bad <- which(!values_match(a, b, tolerance))
    shown <- text[[name]][file_rows][bad]
    data.frame(
      row = bad, column = rep(name, length(bad)), r = as.character(a[bad]),
      alteryx = ifelse(shown == "", NA_character_, shown), stringsAsFactors = FALSE
    )
  })
  empty <- data.frame(
    row = integer(), column = character(), r = character(), alteryx = character(),
    stringsAsFactors = FALSE
  )
  out$differences <- do.call(rbind, c(list(empty), found))
  out$columns <- data.frame(
    column = shared, type = unname(types), differences = vapply(found, nrow, 1L),
    stringsAsFactors = FALSE
  )
  if (check_types) {
    looks <- vapply(text, guess_text_type, "")
    differ <- !is.na(looks) & looks != types & !(looks == "date" & types == "datetime") &
      !(looks == "number" & types == "logical")
    out$type_differences <- data.frame(
      column = shared[differ], r = unname(types[differ]), alteryx = unname(looks[differ]),
      stringsAsFactors = FALSE
    )
  }
  out$equal <- out$rows[[1L]] == out$rows[[2L]] &&
    length(out$only_in_r) == 0L && length(out$only_in_alteryx) == 0L &&
    nrow(out$differences) == 0L && NROW(out$unmatched) == 0L &&
    NROW(out$type_differences) == 0L
  structure(out, class = "yxmd_comparison")
}

# "UTF-8-BOM" also reads files without the byte order mark.
csv_encoding <- function(encoding) {
  if (toupper(encoding) %in% c("UTF-8", "UTF8")) "UTF-8-BOM" else encoding
}

compare_type <- function(x) {
  if (inherits(x, "POSIXt")) {
    "datetime"
  } else if (inherits(x, "Date")) {
    "date"
  } else if (is.logical(x)) {
    if (all(is.na(x)) && length(x) > 0L) "text" else "logical"
  } else if (is.numeric(x)) {
    "number"
  } else {
    "text"
  }
}

# Brings values from R and from the file into the same form. A text that cannot
# be read as the type of the column stays visible as a difference.
normalise <- function(x, type) {
  if (type == "number") {
    if (is.character(x)) {
      x[x == ""] <- NA
      value <- suppressWarnings(as.numeric(x))
      value[!is.na(x) & is.na(value)] <- NaN
      return(value)
    }
    return(as.numeric(x))
  }
  if (inherits(x, "POSIXt")) {
    x <- format(x, "%Y-%m-%d %H:%M:%S")
  } else if (type == "logical" && is.character(x)) {
    key <- tolower(x)
    x <- ifelse(key %in% c("true", "1", "-1"), "TRUE", ifelse(key %in% c("false", "0"), "FALSE", x))
  }
  x <- enc2utf8(as.character(x))
  if (type %in% c("date", "datetime")) x <- sub(" 00:00:00([.]0+)?$", "", x)
  x[is.na(x)] <- ""
  x
}

values_match <- function(a, b, tolerance) {
  if (!is.numeric(a)) {
    return(a == b)
  }
  # NaN marks a text in the file that is not a number.
  unreadable <- is.nan(b)
  (is.na(a) & is.na(b) & !unreadable) | (a == b) %in% TRUE | (abs(a - b) <= tolerance) %in% TRUE
}

# Text columns are sorted first and numbers last, so that small differences in
# numbers do not change which rows are paired.
sort_rows <- function(data, types, tolerance) {
  numbers <- types == "number"
  keys <- c(
    unname(as.list(data[!numbers])),
    lapply(unname(as.list(data[numbers])), function(x) {
      if (tolerance > 0) signif(x, 6) else x
    }),
    unname(as.list(data[numbers]))
  )
  do.call(order, c(keys, list(method = "radix")))
}

pair_rows <- function(r_data, file_data, by) {
  key <- function(data) {
    parts <- lapply(data[by], function(x) {
      if (is.numeric(x)) sprintf("%.15g", x) else x
    })
    do.call(paste, c(unname(parts), sep = "\r"))
  }
  r_key <- key(r_data)
  file_key <- key(file_data)
  if (anyDuplicated(r_key) || anyDuplicated(file_key)) {
    stop("The columns in `by` do not identify each row: some values occur more than once.", call. = FALSE)
  }
  at <- match(r_key, file_key)
  label <- function(k) gsub("\r", ", ", k, fixed = TRUE)
  lone_r <- r_key[is.na(at)]
  lone_file <- setdiff(file_key, r_key)
  list(
    r = which(!is.na(at)), file = at[!is.na(at)],
    unmatched = data.frame(
      key = label(c(lone_r, lone_file)),
      only_in = rep(c("r", "alteryx"), c(length(lone_r), length(lone_file))),
      stringsAsFactors = FALSE
    )
  )
}

guess_text_type <- function(x) {
  x <- x[x != ""]
  if (length(x) == 0L) {
    return(NA_character_)
  }
  if (all(tolower(x) %in% c("true", "false"))) {
    "logical"
  } else if (!anyNA(suppressWarnings(as.numeric(x)))) {
    "number"
  } else if (all(grepl(iso_date, x))) {
    "date"
  } else if (all(grepl(iso_datetime, x))) {
    "datetime"
  } else {
    "text"
  }
}

#' @export
print.yxmd_comparison <- function(x, n = 10L, ...) {
  cat("<Comparison of R and Alteryx output>\n")
  cat(if (x$equal) "The tables are the same.\n" else "The tables are different.\n")
  cat("Rows: ", x$rows[["r"]], " in R, ", x$rows[["alteryx"]], " in Alteryx\n", sep = "")
  cat("Columns compared: ", nrow(x$columns), "\n", sep = "")
  if (length(x$only_in_r)) cat("Only in R: ", paste(x$only_in_r, collapse = ", "), "\n", sep = "")
  if (length(x$only_in_alteryx)) {
    cat("Only in Alteryx: ", paste(x$only_in_alteryx, collapse = ", "), "\n", sep = "")
  }
  show <- function(title, data) {
    if (NROW(data) == 0L) return(invisible())
    cat("\n", title, ":\n", sep = "")
    print(utils::head(data, n), row.names = FALSE)
    if (nrow(data) > n) cat("... and ", nrow(data) - n, " more\n", sep = "")
  }
  show("Rows without a partner", x$unmatched)
  show("Different values", x$differences)
  show("Different types", x$type_differences)
  invisible(x)
}
