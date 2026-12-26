is_true <- function(x) {
  !is.na(x) & tolower(x) == "true"
}

# Text that is safe to place in a one-line R comment. Workflow text is not
# trusted: a line break in it must never end the comment and start code.
one_line <- function(x) {
  trimws(gsub("[[:space:][:cntrl:]\u0085\u2028\u2029]+", " ", x))
}

shorten <- function(x, width = 300L) {
  long <- nchar(x) > width
  x[long] <- paste0(substr(x[long], 1L, width - 4L), " ...")
  x
}

# An R string literal.
r_string <- function(x) {
  out <- gsub("\\", "\\\\", x, fixed = TRUE)
  out <- gsub("\"", "\\\"", out, fixed = TRUE)
  out <- gsub("\n", "\\n", out, fixed = TRUE)
  out <- gsub("\r", "\\r", out, fixed = TRUE)
  out <- gsub("\t", "\\t", out, fixed = TRUE)
  out <- paste0("\"", out, "\"")
  out[is.na(x)] <- "NA_character_"
  out
}

# An R name, with backticks only when they are needed.
r_name <- function(x) {
  plain <- grepl("^([A-Za-z]|[.](?![0-9]))[A-Za-z0-9._]*$", x, perl = TRUE) &
    make.names(x) == x
  quoted <- gsub("\\", "\\\\", x, fixed = TRUE)
  quoted <- gsub("`", "\\`", quoted, fixed = TRUE)
  quoted <- gsub("\n", "\\n", quoted, fixed = TRUE)
  quoted <- gsub("\r", "\\r", quoted, fixed = TRUE)
  ifelse(plain, x, paste0("`", quoted, "`"))
}

r_number <- function(x) {
  out <- sprintf("%.15g", x)
  exact <- !is.na(x) & suppressWarnings(as.numeric(out)) != x
  out[exact] <- sprintf("%.17g", x[exact])
  out[is.na(x)] <- "NA_real_"
  out
}

indent <- function(code, by = 2L) {
  pad <- strrep(" ", by)
  paste0(pad, gsub("\n", paste0("\n", pad), code, fixed = TRUE))
}

# Writes a call on one line when it is short, or one argument per line.
r_call <- function(fun, args, width = 72L) {
  one <- paste0(fun, "(", paste(args, collapse = ", "), ")")
  if (length(args) == 0L || (nchar(one) <= width && !grepl("\n", one, fixed = TRUE))) {
    return(one)
  }
  paste0(fun, "(\n", paste(indent(args), collapse = ",\n"), "\n)")
}

r_vector <- function(items) {
  if (length(items) == 1L) {
    return(items)
  }
  one <- paste0("c(", paste(items, collapse = ", "), ")")
  if (nchar(one) <= 72L) {
    return(one)
  }
  # Fill lines instead of giving each value its own line.
  lines <- character()
  line <- ""
  for (item in paste0(items, c(rep(",", length(items) - 1L), ""))) {
    longer <- if (line == "") item else paste(line, item)
    if (nchar(longer) > 70L && line != "") {
      lines <- c(lines, line)
      longer <- item
    }
    line <- longer
  }
  paste0("c(\n", paste0("  ", c(lines, line), collapse = "\n"), "\n)")
}

named <- function(name, value) {
  paste(r_name(name), "=", value)
}

xml_value <- function(config, xpath, default = NA_character_) {
  found <- xml2::xml_find_first(config, xpath)
  text <- xml2::xml_text(found)
  if (is.na(text)) default else text
}

xml_flag <- function(config, xpath, attr = "value", default = FALSE) {
  value <- xml2::xml_attr(xml2::xml_find_first(config, xpath), attr)
  if (is.na(value)) default else is_true(value)
}
