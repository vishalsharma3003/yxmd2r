# Text of any value, written the way Alteryx writes it.
ax_to_string <- function(x, decimals = NULL, thousands = "") {
  if (is.character(x)) return(x)
  if (is.factor(x)) return(as.character(x))
  if (inherits(x, "POSIXt")) return(format(x, "%Y-%m-%d %H:%M:%S"))
  if (inherits(x, "Date")) return(format(x, "%Y-%m-%d"))
  if (is.logical(x)) return(ifelse(x, "True", "False"))
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x)
  if (!is.null(decimals)) {
    out[ok] <- formatC(as.numeric(x[ok]), format = "f", digits = decimals, big.mark = thousands)
    return(out)
  }
  out[ok] <- sprintf("%.15g", as.numeric(x[ok]))
  long <- ok & grepl("e", out)
  out[long] <- vapply(x[long], format, "", digits = 15, scientific = FALSE)
  out
}

# Reads the number at the start of a text, as ToNumber() does in Alteryx.
# "1,234.5 kg" gives 1234.5. Text without a number gives 0, or NA if keep_nulls.
ax_to_number <- function(x, keep_nulls = FALSE) {
  if (is.character(x)) {
    pattern <- "^[+-]?([0-9][0-9, ']*([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?"
    text <- trimws(x)
    found <- regexpr(pattern, text)
    x <- rep(NA_character_, length(text))
    hit <- !is.na(found) & found > 0
    x[hit] <- gsub("[, ']", "", substr(text[hit], 1, attr(found, "match.length")[hit]))
  }
  x <- as.numeric(x)
  if (!keep_nulls) x[is.na(x)] <- 0
  x
}

# Whole numbers: Alteryx rounds numbers, but cuts off the decimals of text.
ax_to_integer <- function(x) {
  if (is.character(x)) return(trunc(ax_to_number(x, keep_nulls = TRUE)))
  x <- as.numeric(x)
  sign(x) * floor(abs(x) + 0.5)
}

# TRUE for "True" and for numbers other than 0.
ax_to_bool <- function(x) {
  if (is.logical(x)) return(x)
  if (is.numeric(x)) return(x != 0)
  out <- tolower(x) == "true" | ax_to_number(x) != 0
  out[is.na(x)] <- NA
  out
}

# Reads dates from "YYYY-MM-DD" text, date-times, or days since 1899-12-30.
ax_to_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(format(x, "%Y-%m-%d")))
  if (is.numeric(x)) return(as.Date(floor(x), origin = "1899-12-30"))
  as.Date(substr(x, 1, 10), format = "%Y-%m-%d")
}

# Reads date-times. All date-times are kept in UTC, so no clock changes apply.
ax_to_datetime <- function(x) {
  if (inherits(x, "POSIXct")) return(x)
  if (is.numeric(x) && !inherits(x, "Date")) {
    return(as.POSIXct(round(x * 86400), origin = "1899-12-30", tz = "UTC"))
  }
  text <- as.character(x)
  dates_only <- !is.na(text) & nchar(text) == 10
  text[dates_only] <- paste(text[dates_only], "00:00:00")
  as.POSIXct(strptime(text, "%Y-%m-%d %H:%M:%S", tz = "UTC"))
}

# In Alteryx, Null = Null is true and Null = value is false.
ax_equal <- function(x, y) {
  (x == y) %in% TRUE | (is.na(x) & is.na(y))
}

# In Alteryx, <= and >= are true for two nulls, and false for a single null.
ax_at_most <- function(x, y) {
  (x <= y) %in% TRUE | (is.na(x) & is.na(y))
}
ax_at_least <- function(x, y) {
  (x >= y) %in% TRUE | (is.na(x) & is.na(y))
}

# Compares text by character code, so the result is the same on every computer.
# Gives a negative number if x comes first, 0 if equal, positive if y is first.
ax_compare_text <- function(x, y) {
  sorted <- sort(unique(c(x, y)), method = "radix")
  match(x, sorted, incomparables = NA) - match(y, sorted, incomparables = NA)
}

# Joins text with "+". Null counts as empty text, unless every part is Null.
ax_join_text <- function(...) {
  parts <- lapply(list(...), ax_to_string)
  size <- if (any(lengths(parts) == 0)) 0 else max(lengths(parts))
  parts <- lapply(parts, rep_len, size)
  all_null <- Reduce(`&`, lapply(parts, is.na))
  parts <- lapply(parts, function(p) ifelse(is.na(p), "", p))
  out <- do.call(paste0, parts)
  out[all_null] <- NA_character_
  out
}

# "+" when the type is only known at run time: joins text or adds numbers.
ax_add <- function(x, y) {
  if (is.character(x) || is.character(y)) ax_join_text(x, y) else x + y
}

# Dividing by 0 gives Null in Alteryx, not infinity.
ax_divide <- function(x, y) {
  out <- x / y
  out[is.infinite(out) | is.nan(out)] <- NA
  out
}

# Remainder of whole numbers, with the sign of the first number.
ax_mod <- function(x, y) {
  x <- trunc(x)
  y <- trunc(y)
  out <- x - y * trunc(x / y)
  out[is.nan(out)] <- NA
  out
}

# Rounds to a multiple. Halves go up: 2.5 gives 3 and -1.5 gives -1.
ax_round <- function(x, multiple = 1) {
  signif(floor(x / multiple + 0.5) * multiple, 15)
}

ax_ceiling <- function(x, multiple = 1) {
  signif(ceiling(x / multiple) * multiple, 15)
}

ax_floor <- function(x, multiple = 1) {
  signif(floor(x / multiple) * multiple, 15)
}

# Applies a function across several values in the same row.
ax_by_row <- function(f, ...) {
  values <- cbind(...)
  apply(values, 1, function(row) {
    row <- row[!is.na(row)]
    if (length(row) == 0) NA_real_ else f(row)
  })
}

# Average across a row, where Alteryx counts Null as 0.
ax_row_average <- function(...) {
  values <- cbind(...)
  values[is.na(values)] <- 0
  rowMeans(values)
}

# Null text has length 0 in Alteryx.
ax_length <- function(x) {
  out <- as.numeric(nchar(ax_to_string(x)))
  out[is.na(x)] <- 0
  out
}

ax_contains <- function(x, target, ignore_case = TRUE) {
  x <- ax_to_string(x)
  if (ignore_case) {
    x <- tolower(x)
    target <- tolower(target)
  }
  if (length(target) == 1) {
    found <- grepl(target, x, fixed = TRUE)
  } else {
    found <- mapply(grepl, target, x, MoreArgs = list(fixed = TRUE), USE.NAMES = FALSE)
  }
  as.logical(found) & !is.na(x) & !is.na(target)
}

ax_starts_with <- function(x, target, ignore_case = TRUE) {
  x <- ax_to_string(x)
  if (ignore_case) {
    x <- tolower(x)
    target <- tolower(target)
  }
  startsWith(x, target) %in% TRUE
}

ax_ends_with <- function(x, target, ignore_case = TRUE) {
  x <- ax_to_string(x)
  if (ignore_case) {
    x <- tolower(x)
    target <- tolower(target)
  }
  endsWith(x, target) %in% TRUE
}

# Position of a text, counted from 0. Gives -1 when it is not found.
ax_find_string <- function(x, target) {
  find <- function(target, x) if (is.na(target)) NA else regexpr(target, x, fixed = TRUE)
  at <- as.numeric(mapply(find, target, ax_to_string(x), USE.NAMES = FALSE))
  ifelse(is.na(at) | at < 0, -1, at - 1)
}

# A length below 0 leaves the text unchanged.
ax_left <- function(x, n) {
  x <- ax_to_string(x)
  if (length(x) == 1) x <- rep_len(x, length(n))
  n <- rep_len(n, length(x))
  substr(x, 1, ifelse(n < 0, nchar(x), n))
}

ax_right <- function(x, n) {
  x <- ax_to_string(x)
  if (length(x) == 1) x <- rep_len(x, length(n))
  n <- rep_len(n, length(x))
  substr(x, ifelse(n < 0, 1, nchar(x) - n + 1), nchar(x))
}

# The start position is counted from 0.
ax_substring <- function(x, start, length = Inf) {
  x <- ax_to_string(x)
  if (length(x) == 1) x <- rep_len(x, max(length(start), length(length)))
  substr(x, start + 1, pmin(start + length, nchar(x)))
}

ax_title_case <- function(x) {
  gsub("(^|[^\\p{L}\\p{N}'])(\\p{L})", "\\1\\U\\2", tolower(ax_to_string(x)), perl = TRUE)
}

ax_pad <- function(x, width, pad, side) {
  x <- ax_to_string(x)
  missing <- pmax(0, width - nchar(x))
  fill <- strrep(substr(pad, 1, 1), ifelse(is.na(missing), 0, missing))
  out <- if (side == "left") paste0(fill, x) else paste0(x, fill)
  out[is.na(x)] <- NA_character_
  out
}

# Removes any of the given characters from the ends of a text.
ax_trim <- function(x, characters, side = "both") {
  set <- paste0("[", gsub("([]\\[\\\\^-])", "\\\\\\1", characters, perl = TRUE), "]+")
  x <- ax_to_string(x)
  if (side != "right") x <- sub(paste0("^", set), "", x, perl = TRUE)
  if (side != "left") x <- sub(paste0(set, "$"), "", x, perl = TRUE)
  x
}

# Replaces text where the target or the replacement differs from row to row.
ax_replace <- function(x, target, replacement, first = FALSE) {
  swap <- function(x, target, replacement) {
    if (is.na(x) || is.na(target) || target == "") return(x)
    if (is.na(replacement)) replacement <- ""
    (if (first) sub else gsub)(target, replacement, x, fixed = TRUE)
  }
  as.character(mapply(swap, ax_to_string(x), target, replacement, USE.NAMES = FALSE))
}

# Replaces every single character that is listed in `characters`.
ax_replace_char <- function(x, characters, replacement) {
  replacement <- substr(replacement, 1, 1)
  x <- ax_to_string(x)
  for (one in strsplit(characters, "")[[1]]) {
    x <- gsub(one, replacement, x, fixed = TRUE)
  }
  x
}

ax_reverse <- function(x) {
  letters <- strsplit(ax_to_string(x), "")
  out <- vapply(letters, function(l) paste(rev(l), collapse = ""), "")
  out[is.na(x)] <- NA_character_
  out
}

# The word at a position, counted from 0. Words are separated by spaces.
ax_get_word <- function(x, n) {
  words <- strsplit(trimws(ax_to_string(x)), " +")
  as.character(mapply(function(w, n) if (n < 0) NA else w[n + 1], words, n))
}

ax_count_words <- function(x) {
  words <- strsplit(trimws(ax_to_string(x)), " +")
  as.numeric(lengths(words)) * !is.na(x)
}

ax_strip_quotes <- function(x) {
  sub("^([\"'])(.*)\\1$", "\\2", ax_to_string(x))
}

# TRUE when the whole text matches the pattern.
ax_regex_match <- function(x, pattern, ignore_case = TRUE) {
  x <- ax_to_string(x)
  grepl(paste0("^(?:", pattern, ")$"), x, ignore.case = ignore_case, perl = TRUE) & !is.na(x)
}

# Alteryx writes the groups of a match as $1, and R writes them as \1.
ax_regex_replace <- function(x, pattern, replacement, ignore_case = TRUE) {
  replacement <- gsub("\\", "\\\\", replacement, fixed = TRUE)
  replacement <- gsub("[$]([0-9])", "\\\\\\1", replacement)
  gsub(pattern, replacement, ax_to_string(x), ignore.case = ignore_case, perl = TRUE)
}

ax_regex_count <- function(x, pattern, ignore_case = TRUE) {
  found <- gregexpr(pattern, ax_to_string(x), ignore.case = ignore_case, perl = TRUE)
  vapply(found, function(f) sum(f > 0, na.rm = TRUE), 0)
}

ax_char_to_int <- function(x) {
  code <- function(one) if (is.na(one) || one == "") NA_real_ else as.numeric(utf8ToInt(one)[1])
  vapply(enc2utf8(ax_to_string(x)), code, 0, USE.NAMES = FALSE)
}

ax_char_from_int <- function(x) {
  character <- function(code) if (is.na(code) || code < 1) NA_character_ else intToUtf8(code)
  vapply(x, character, "")
}

ax_is_integer <- function(x) {
  if (is.character(x)) {
    return(grepl("^[+-]?[0-9]+$", x))
  }
  if (!is.numeric(x)) {
    return(rep(FALSE, length(x)))
  }
  !is.na(x) & x == trunc(x)
}

# The current date and time on this computer's clock.
ax_now <- function() {
  ax_to_datetime(format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
}

ax_date_part <- function(x, part) {
  x <- as.POSIXlt(ax_to_datetime(x), tz = "UTC")
  as.numeric(switch(part,
    year = x$year + 1900, quarter = x$mon %/% 3 + 1, month = x$mon + 1,
    day = x$mday, hour = x$hour, minute = x$min, second = floor(x$sec)
  ))
}

# Adds whole units. A month that is too short gives its last day.
ax_date_add <- function(x, n, unit) {
  x <- ax_to_datetime(x)
  n <- trunc(as.numeric(n))
  unit <- sub("s$", "", tolower(unit))
  seconds <- c(second = 1, sec = 1, minute = 60, min = 60, hour = 3600, day = 86400)
  if (unit %in% names(seconds)) return(x + n * seconds[[unit]])
  if (!unit %in% c("month", "year")) stop("Unknown date unit: ", unit)
  months <- if (unit == "year") 12 * n else n
  parts <- as.POSIXlt(x, tz = "UTC")
  index <- (parts$year + 1900) * 12 + parts$mon + months
  first_day <- function(i) ISOdate(i %/% 12, i %% 12 + 1, 1, 0, tz = "UTC")
  last <- as.POSIXlt(first_day(index + 1) - 86400, tz = "UTC")$mday
  time_of_day <- parts$hour * 3600 + parts$min * 60 + parts$sec
  first_day(index) + (pmin(parts$mday, last) - 1) * 86400 + time_of_day
}

# First date minus second date, in whole units.
ax_date_diff <- function(x, y, unit) {
  x <- ax_to_datetime(x)
  y <- ax_to_datetime(y)
  unit <- sub("s$", "", tolower(unit))
  seconds <- c(second = 1, sec = 1, minute = 60, min = 60, hour = 3600, day = 86400)
  if (unit %in% names(seconds)) {
    return(trunc((as.numeric(x) - as.numeric(y)) / seconds[[unit]]))
  }
  if (!unit %in% c("month", "year")) stop("Unknown date unit: ", unit)
  later <- as.POSIXlt(pmax(x, y), tz = "UTC")
  earlier <- as.POSIXlt(pmin(x, y), tz = "UTC")
  # A month only counts once the day of the month has been reached.
  months <- 12 * (later$year - earlier$year) + later$mon - earlier$mon -
    (later$mday < earlier$mday)
  sign(as.numeric(x) - as.numeric(y)) * (if (unit == "year") months %/% 12 else months)
}

# Cuts a date-time down to the start of a unit.
ax_date_trim <- function(x, unit) {
  x <- ax_to_datetime(x)
  unit <- sub("s$", "", tolower(unit))
  if (unit == "lastofmonth") {
    return(ax_date_add(ax_date_trim(x, "month"), 1, "month") - 1)
  }
  pattern <- switch(unit,
    year = "%Y-01-01 00:00:00", month = , firstofmonth = "%Y-%m-01 00:00:00",
    day = "%Y-%m-%d 00:00:00", hour = "%Y-%m-%d %H:00:00",
    minute = "%Y-%m-%d %H:%M:00", second = "%Y-%m-%d %H:%M:%S",
    stop("Unknown date unit: ", unit)
  )
  ax_to_datetime(format(x, pattern))
}

ax_date_format <- function(x, pattern = "%Y-%m-%d %H:%M:%S") {
  format(ax_to_datetime(x), gsub("%h", "%b", pattern, fixed = TRUE))
}

# Reads a date-time written in the given format. "/" and "-" are the same.
ax_date_parse <- function(x, pattern) {
  text <- gsub("/", "-", x, fixed = TRUE)
  pattern <- gsub("%h", "%b", gsub("/", "-", pattern, fixed = TRUE), fixed = TRUE)
  if (!grepl("%[dejT]", pattern)) {
    # Without a day, Alteryx uses the first day of the month.
    text <- ifelse(is.na(text), NA, paste("01", text))
    pattern <- paste("%d", pattern)
  }
  out <- strptime(text, pattern, tz = "UTC")
  if (grepl("%y", pattern, fixed = TRUE)) {
    # Two-digit years run from 66 years ago to 33 years ahead.
    this_year <- as.numeric(format(Sys.Date(), "%Y")) - 1900
    ahead <- (out$year > this_year + 33) %in% TRUE
    behind <- (out$year < this_year - 66) %in% TRUE
    out$year <- out$year - 100 * ahead + 100 * behind
  }
  as.POSIXct(out)
}

# Text sorted without regard to upper and lower case; other values unchanged.
ax_ignore_case <- function(x) {
  if (is.character(x)) tolower(x) else x
}

# Summarises the values that are not Null. A group with only nulls gives Null.
ax_summary <- function(x, f) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(if (is.numeric(x)) NA_real_ else x[NA_integer_])
  f(x)
}

# Smallest and largest value. Text is compared by character code.
ax_smallest <- function(x) {
  sort(x, method = "radix")[1]
}
ax_largest <- function(x) {
  sort(x, method = "radix", decreasing = TRUE)[1]
}

# The most frequent value. When several are equally frequent, the smallest.
ax_most_frequent <- function(x) {
  values <- sort(unique(x), method = "radix")
  values[which.max(tabulate(match(x, values)))]
}

# Joins the values of a group into one text, and skips nulls.
ax_concatenate <- function(x, separator = ",", start = "", end = "") {
  ax_summary(ax_to_string(x), function(v) {
    paste0(start, paste(v, collapse = separator), end)
  })
}

# Gives tables the column names of the first table that has a column in the
# same position, so that they can be stacked by position.
ax_match_positions <- function(tables) {
  target <- character()
  for (i in seq_along(tables)) {
    own <- names(tables[[i]])
    if (length(own) > length(target)) {
      extra <- own[-seq_along(target)]
      if (length(target) == 0) extra <- own
      target <- make.unique(c(target, extra), sep = "")
    }
    names(tables[[i]]) <- target[seq_along(own)]
  }
  tables
}

# Writes dates and True/False values as Alteryx does in a CSV file.
ax_csv_text <- function(data) {
  for (name in names(data)) {
    if (!is.numeric(data[[name]])) data[[name]] <- ax_to_string(data[[name]])
  }
  data
}
