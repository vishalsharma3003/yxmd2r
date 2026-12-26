# One function per Alteryx tool. Each gets the tool, the conversion context and
# the incoming tables, and returns the R code and the outgoing tables:
#   list(code = <lines>, outputs = list(<anchor> = list(var = , schema = )))

tool_table <- function() {
  list(
    "Text Input" = list(convert = convert_text_input, inputs = character()),
    "Input Data" = list(convert = convert_input, inputs = character()),
    "Output Data" = list(convert = convert_output, inputs = "Input"),
    "Select" = list(convert = convert_select, inputs = "Input"),
    "Filter" = list(convert = convert_filter, inputs = "Input"),
    "Formula" = list(convert = convert_formula, inputs = "Input"),
    "Join" = list(convert = convert_join, inputs = c("Left", "Right")),
    "Union" = list(convert = convert_union, inputs = "many"),
    "Summarize" = list(convert = convert_summarize, inputs = "Input"),
    "Sort" = list(convert = convert_sort, inputs = "Input"),
    "Unique" = list(convert = convert_unique, inputs = "Input"),
    "Sample" = list(convert = convert_sample, inputs = "Input"),
    "Record ID" = list(convert = convert_record_id, inputs = "Input")
  )
}

# Tools that show or organise things and do not change data.
silent_tools <- function() {
  c("Browse", "Comment", "Container", "Explorer Box")
}

# Code building blocks ------------------------------------------------------

# var <- source |>
#   step() |>
#   step()
pipe <- function(var, source, steps) {
  if (length(steps) == 0L) {
    return(paste(var, "<-", source))
  }
  paste(c(paste(var, "<-", source), indent(steps)), collapse = " |>\n")
}

# Assigns a value to a data.table column.
dt_set <- function(var, name, value) {
  code <- paste0(var, "[, ", r_name(name), " := ", value, "]")
  if (nchar(code) > 80L && !grepl("\n", value, fixed = TRUE)) {
    code <- paste0(var, "[, ", r_name(name), " :=\n", indent(value), "]")
  }
  code
}

output <- function(var, schema) list(var = var, schema = schema)

xml_table <- function(config, xpath, attrs) {
  found <- xml2::xml_find_all(config, xpath)
  out <- lapply(attrs, function(a) xml2::xml_attr(found, a))
  names(out) <- attrs
  as.data.frame(out, stringsAsFactors = FALSE)
}

# The terms for arrange() or order() that sort like Alteryx.
order_terms <- function(names, ctx, descending = FALSE, dictionary = FALSE) {
  descending <- rep_len(descending, length(names))
  unlist(Map(function(name, down) {
    field <- ctx$find_field(name)
    column <- r_name(field$name)
    value <- column
    tie <- NULL
    flip <- function(x) if (ctx$tidy) paste0("desc(", x, ")") else paste0("-", x)
    if (dictionary && field$type %in% c("str", "unknown")) {
      value <- paste0(if (field$type == "str") "tolower(" else "ax_ignore_case(", column, ")")
      if (field$type == "str") tie <- if (down) column else flip(column)
    }
    if (down) {
      c(paste0("is.na(", column, ")"), flip(value), tie)
    } else {
      c(paste0("!is.na(", column, ")"), value, tie)
    }
  }, names, descending), use.names = FALSE)
}

# Adds the sorting that an Alteryx tool does by itself.
arrange_step <- function(names, ctx) {
  if (!ctx$match_order || length(names) == 0L) {
    return(NULL)
  }
  ctx$assume("sort")
  terms <- order_terms(names, ctx)
  if (ctx$tidy) r_call("arrange", terms) else paste0("[", r_call("order", terms), "]")
}

actual_names <- function(names, ctx) {
  vapply(names, function(n) ctx$find_field(n)$name, "", USE.NAMES = FALSE)
}

r_strings <- function(x) r_vector(r_string(x))

# Input ---------------------------------------------------------------------

convert_text_input <- function(tool, ctx, inputs) {
  config <- tool$config
  fields <- xml_table(config, "./Fields/Field", "name")$name
  rows <- xml2::xml_find_all(config, "./Data/r")
  cells <- lapply(rows, function(row) {
    found <- xml2::xml_find_all(row, "./c")
    text <- xml2::xml_text(found)[seq_along(fields)]
    text[!is.na(text) & text == ""] <- NA_character_
    text
  })
  columns <- lapply(seq_along(fields), function(i) vapply(cells, `[[`, "", i))
  saved <- tool$fields

  types <- lapply(seq_along(fields), function(i) {
    at <- match(fields[i], saved$name)
    if (is.na(at)) guess_type(columns[[i]]) else saved$type[at]
  })
  sizes <- lapply(seq_along(fields), function(i) {
    at <- match(fields[i], saved$name)
    if (is.na(at)) max(1L, nchar(columns[[i]]), na.rm = TRUE) else saved$size[at]
  })
  schema <- alteryx_schema(fields, as.character(types), as.character(sizes))
  code <- vapply(seq_along(fields), function(i) {
    named(fields[i], column_code(columns[[i]], schema$fields$type[i]))
  }, "")
  if ("datetime" %in% schema$fields$type) ctx$assume("datetime")
  ctx$assume("numbers")

  own_arguments <- c("key", "keep.rownames", "check.names", "stringsAsFactors", ".rows", ".name_repair")
  value <- if (any(fields %in% own_arguments)) {
    # These column names would be read as settings of tibble() or data.table().
    r_call(if (ctx$tidy) "as_tibble" else "as.data.table", r_call("list", code))
  } else {
    r_call(if (ctx$tidy) "tibble" else "data.table", code)
  }
  list(
    code = paste(tool$var, "<-", value),
    outputs = list(Output = output(tool$var, schema))
  )
}

# Alteryx picks the narrowest type for a Text Input column. This is used only
# when the workflow file does not say which type was picked.
guess_type <- function(x) {
  x <- x[!is.na(x)]
  all_match <- function(pattern) length(x) > 0L && all(grepl(pattern, x))
  # Codes such as "007" stay text, so that the zeros are not lost.
  if (all_match("^-?(0|[1-9][0-9]{0,14})$")) {
    "Int64"
  } else if (all_match("^-?(0|[1-9][0-9]*)([.][0-9]+)?$")) {
    "Double"
  } else if (all_match(iso_date)) {
    "Date"
  } else if (all_match(iso_datetime)) {
    "DateTime"
  } else {
    "V_String"
  }
}

column_code <- function(x, type) {
  if (length(x) == 0L) {
    return(switch(type,
      num = "numeric()", bool = "logical()", date = "as.Date(character())",
      datetime = "as.POSIXct(character(), tz = \"UTC\")", "character()"
    ))
  }
  if (all(is.na(x))) {
    return(if (length(x) == 1L) typed_null(type) else paste0("rep(", typed_null(type), ", ", length(x), ")"))
  }
  text <- r_string(x)
  text[is.na(x)] <- "NA"
  switch(type,
    num = r_vector(sub("NA_real_", "NA", r_number(suppressWarnings(as.numeric(x))), fixed = TRUE)),
    bool = r_vector(ifelse(is.na(x), "NA", ifelse(tolower(x) %in% c("true", "1"), "TRUE", "FALSE"))),
    date = paste0("as.Date(", r_vector(text), ")"),
    datetime = paste0("as.POSIXct(", r_vector(text), ", tz = \"UTC\")"),
    r_vector(text)
  )
}

# Splits "C:\data\book.xlsx|||`Sheet1$A1:C9`" into its parts.
read_location <- function(tool, ctx) {
  text <- expand_constants(xml_value(tool$config, "./File", ""), ctx)
  parts <- strsplit(text, "|||", fixed = TRUE)[[1L]]
  path <- if (length(parts) > 0L) trimws(parts[1L]) else ""
  sheet <- if (length(parts) > 1L) gsub("[`']", "", parts[2L]) else ""
  range <- if (grepl("$", sheet, fixed = TRUE)) sub("^[^$]*[$]", "", sheet) else ""
  code <- xml2::xml_attr(xml2::xml_find_first(tool$config, "./File"), "FileFormat")
  extension <- tolower(sub("^.*[.]", "", path))
  format <- if (extension %in% c("xlsx", "xlsm", "xls")) {
    "excel"
  } else if (code %in% "0" || extension %in% c("csv", "tsv", "txt")) {
    "csv"
  } else {
    extension
  }
  list(
    path = gsub("\\", "/", path, fixed = TRUE), format = format,
    sheet = sub("[$].*$", "", sheet), range = gsub("$", "", range, fixed = TRUE)
  )
}

read_delimiter <- function(tool, ctx) {
  # "Delimeter" is how Alteryx spells it.
  text <- xml_value(tool$config, "./FormatSpecificOptions/Delimeter", ",")
  text <- switch(text, "\\t" = "\t", "\\s" = " ", text)
  if (nchar(text) != 1L) {
    ctx$todo("The delimiter \"", text, "\" is not supported. A comma is used.")
    text <- ","
  }
  text
}

file_variable <- function(tool, ctx, path) {
  name <- paste0(tool$var, "_path")
  ctx$files[[name]] <- path
  name
}

convert_input <- function(tool, ctx, inputs) {
  config <- tool$config
  file <- read_location(tool, ctx)
  if (file$path == "" || !file$format %in% c("csv", "excel")) {
    what <- if (file$path == "") "without a file" else paste0("of type \"", file$format, "\"")
    ctx$unsupported("Input Data ", what, " is not supported. Only CSV and Excel files are.")
    return(NULL)
  }
  if (grepl("[*?]", file$path)) {
    ctx$unsupported("Reading several files with a wildcard (", basename(file$path), ") is not supported.")
    return(NULL)
  }
  if (nzchar(xml2::xml_attr(xml2::xml_find_first(config, "./File"), "OutputFileName", default = ""))) {
    ctx$todo("The option to add the file name as a field is not supported.")
  }
  path <- file_variable(tool, ctx, file$path)
  limit <- suppressWarnings(as.numeric(
    xml2::xml_attr(xml2::xml_find_first(config, "./File"), "RecordLimit")
  ))
  first_line <- suppressWarnings(as.numeric(
    xml_value(config, "./FormatSpecificOptions/ImportLine", "1")
  ))
  skip <- if (is.na(first_line)) 0 else first_line - 1
  if (file$format == "csv") {
    read_csv_code(tool, ctx, path, limit, skip)
  } else {
    read_excel_code(tool, ctx, path, file, limit, skip)
  }
}

read_csv_code <- function(tool, ctx, path, limit, skip) {
  config <- tool$config
  header <- !identical(tolower(xml_value(config, "./FormatSpecificOptions/HeaderRow", "True")), "false")
  delimiter <- read_delimiter(tool, ctx)
  quotes <- xml_value(config, "./FormatSpecificOptions/IgnoreQuotes", "DoubleQuotes")
  if (!quotes %in% c("", "DoubleQuotes")) {
    ctx$todo("The setting for delimiters in quotes (", quotes, ") is not supported.")
  }
  code_page <- xml_value(config, "./FormatSpecificOptions/CodePage", "65001")
  encoding <- switch(code_page, "65001" = "UTF-8", "28591" = "latin1", "1252" = "windows-1252", NA)
  if (is.na(encoding)) {
    ctx$todo("The code page ", code_page, " is not supported. The file is read as UTF-8.")
    encoding <- "UTF-8"
  }
  ctx$assume("csv")

  if (ctx$tidy) {
    args <- c(
      path,
      if (delimiter != ",") paste("delim =", r_string(delimiter)),
      if (!header) "col_names = FALSE",
      "col_types = readr::cols(.default = \"c\")",
      "na = \"\"", "trim_ws = FALSE",
      if (skip > 0) paste("skip =", skip),
      if (!is.na(limit)) paste("n_max =", r_number(limit)),
      if (encoding != "UTF-8") paste0("locale = readr::locale(encoding = ", r_string(encoding), ")")
    )
    read <- r_call(if (delimiter == ",") "readr::read_csv" else "readr::read_delim", args)
    code <- pipe(tool$var, read, if (!header) {
      "rename_with(~ paste0(\"Field_\", seq_along(.x)))"
    })
  } else {
    args <- c(
      path, paste("sep =", r_string(delimiter)),
      if (!header) "header = FALSE" else "header = TRUE",
      "colClasses = \"character\"", "na.strings = \"\"", "strip.white = FALSE",
      if (skip > 0) paste("skip =", skip),
      if (!is.na(limit)) paste("nrows =", r_number(limit)),
      paste("encoding =", if (encoding == "UTF-8") "\"UTF-8\"" else "\"Latin-1\"")
    )
    code <- c(
      paste(tool$var, "<-", r_call("fread", args)),
      if (!header) {
        paste0("setnames(", tool$var, ", paste0(\"Field_\", seq_along(", tool$var, ")))")
      }
    )
  }
  saved <- tool$fields$name
  schema <- new_schema(
    saved, rep("str", length(saved)),
    size = vapply(tool$fields$size, text_size, numeric(1), USE.NAMES = FALSE),
    complete = length(saved) > 0L, default = "str"
  )
  list(code = code, outputs = list(Output = output(tool$var, schema)))
}

read_excel_code <- function(tool, ctx, path, file, limit, skip) {
  if (grepl("^<", file$sheet)) {
    ctx$unsupported("Reading the list of sheet names is not supported.")
    return(NULL)
  }
  # In an Excel input, FirstRowData = True means that there is no header row.
  no_header <- identical(
    tolower(xml_value(tool$config, "./FormatSpecificOptions/FirstRowData", "False")), "true"
  )
  use_range <- file$range != ""
  args <- c(
    path,
    if (file$sheet != "" && !use_range) paste("sheet =", r_string(file$sheet)),
    if (use_range) paste("range =", r_string(paste0("'", file$sheet, "'!", file$range))),
    if (no_header) c("col_names = FALSE", ".name_repair = \"unique_quiet\""),
    if (skip > 0 && !use_range) paste("skip =", skip),
    if (!is.na(limit) && !use_range) paste("n_max =", r_number(limit))
  )
  saved <- tool$fields
  schema <- alteryx_schema(saved$name, saved$type, saved$size, complete = nrow(saved) > 0L)
  # readxl returns numbers, text, date-times or True/False. Columns that
  # Alteryx saw as another type are converted.
  changes <- list()
  for (i in which(schema$fields$type %in% c("date", "str"))) {
    x <- piece(r_name(saved$name[i]), "unknown")
    changes[[saved$name[i]]] <- call_piece(
      if (schema$fields$type[i] == "date") "ax_to_date" else "ax_to_string", list(x), "str"
    )$code
  }
  read <- r_call("readxl::read_excel", args)
  if (ctx$tidy) {
    code <- pipe(tool$var, read, c(
      if (no_header) "rename_with(~ paste0(\"Field_\", seq_along(.x)))",
      if (length(changes)) r_call("mutate", named(names(changes), unlist(changes)))
    ))
  } else {
    code <- c(
      paste(tool$var, "<-", r_call("as.data.table", read)),
      if (no_header) paste0("setnames(", tool$var, ", paste0(\"Field_\", seq_along(", tool$var, ")))"),
      vapply(names(changes), function(n) dt_set(tool$var, n, changes[[n]]), "", USE.NAMES = FALSE)
    )
  }
  list(code = code, outputs = list(Output = output(tool$var, schema)))
}

convert_output <- function(tool, ctx, inputs) {
  config <- tool$config
  source <- inputs[[1L]]
  file <- read_location(tool, ctx)
  if (file$path == "" || !file$format %in% c("csv", "excel") || grepl("[.](xls|xlsm)$", tolower(file$path))) {
    what <- if (file$path == "") "without a file" else paste0("of type \"", sub("^.*[.]", "", file$path), "\"")
    ctx$unsupported("Output Data ", what, " is not supported. Only .csv and .xlsx files are.")
    return(NULL)
  }
  if (xml_flag(config, "./MultiFile")) {
    ctx$todo("Taking the file name from a field is not supported. All rows go to one file.")
  }
  path <- file_variable(tool, ctx, file$path)
  if (file$format == "excel") {
    option <- tolower(xml_value(config, "./FormatSpecificOptions/OutputOption", "OverwriteFile"))
    guard <- NULL
    if (!grepl("file|remove", option)) {
      # writexl always replaces the whole file, so never do that unasked.
      ctx$todo(
        "Adding to an existing Excel file (option \"", option, "\") is not supported. ",
        "The script writes a new file and stops if the file already exists."
      )
      guard <- c(
        paste0("if (file.exists(", path, ")) {"),
        paste0("  stop(\"This file already exists: \", ", path, ")"), "}"
      )
    }
    sheet <- if (file$sheet == "") "Sheet1" else file$sheet
    write <- r_call("writexl::write_xlsx", c(
      paste0("list(", named(sheet, source$var), ")"), path
    ))
    return(list(code = c(guard, write), outputs = list()))
  }
  header <- !identical(tolower(xml_value(config, "./FormatSpecificOptions/HeaderRow", "True")), "false")
  delimiter <- read_delimiter(tool, ctx)
  windows <- identical(toupper(xml_value(config, "./FormatSpecificOptions/LineEndStyle", "")), "CRLF")
  quote_all <- identical(tolower(xml_value(config, "./FormatSpecificOptions/ForceQuotes", "")), "true")
  code_page <- xml_value(config, "./FormatSpecificOptions/CodePage", "65001")
  if (code_page != "65001") {
    ctx$note("The file is written as UTF-8, while Alteryx used code page ", code_page, ".")
  }
  data <- paste0("ax_csv_text(", source$var, ")")
  if (ctx$tidy) {
    write <- r_call("readr::write_delim", c(
      data, path, paste("delim =", r_string(delimiter)), "na = \"\"",
      if (!header) "col_names = FALSE",
      if (quote_all) "quote = \"all\"",
      if (windows) "eol = \"\\r\\n\""
    ))
  } else {
    write <- r_call("fwrite", c(
      data, path, paste("sep =", r_string(delimiter)), "na = \"\"",
      if (!header) "col.names = FALSE",
      if (quote_all) "quote = TRUE",
      paste("eol =", if (windows) "\"\\r\\n\"" else "\"\\n\"")
    ))
  }
  list(code = write, outputs = list())
}

# Preparation ---------------------------------------------------------------

read_select <- function(config) {
  fields <- xml_table(
    config, "./SelectFields/SelectField",
    c("field", "selected", "rename", "type", "size", "input")
  )
  fields$selected <- is_true(fields$selected)
  fields$rename[!is.na(fields$rename) & fields$rename == ""] <- NA
  fields$type[!is.na(fields$type) & fields$type == ""] <- NA
  is_rest <- fields$field == "*Unknown"
  list(
    fields = fields[!is_rest, , drop = FALSE],
    rest = if (any(is_rest)) fields$selected[is_rest][1L] else TRUE,
    rest_at = if (any(is_rest)) which(is_rest)[1L] else nrow(fields) + 1L,
    reorder = xml_flag(config, "./OrderChanged")
  )
}

drop_columns <- function(var, names) {
  columns <- if (length(names) == 1L) r_name(names) else r_strings(names)
  paste0(var, "[, ", columns, " := NULL]")
}

# Applies the settings of a Select tool, which are also part of a Join tool.
# Returns the steps for a pipe, or the lines for a data.table.
select_code <- function(select, var, ctx) {
  schema <- ctx$schema
  fields <- select$fields
  at <- vapply(fields$field, find_name, integer(1), among = schema$fields$name)
  if (schema$complete && anyNA(at)) {
    ctx$note("Ignored fields that are no longer in the data: ", paste(fields$field[is.na(at)], collapse = ", "), ".")
    fields <- fields[!is.na(at), , drop = FALSE]
    at <- at[!is.na(at)]
  }
  fields$field[!is.na(at)] <- schema$fields$name[at[!is.na(at)]]
  fields$new <- ifelse(is.na(fields$rename), fields$field, fields$rename)

  # Type changes come first and use the old names.
  changes <- list()
  for (i in which(fields$selected & !is.na(fields$type))) {
    old <- schema_field(schema, fields$field[i])
    before <- piece(r_name(old$name), old$type, whole = old$whole, size = old$size)
    after <- convert_type(before, fields$type[i], fields$size[i], ctx)
    if (after$code != before$code) changes[[old$name]] <- after$code
    schema <- schema_set(schema, old$name, after)
  }

  listed <- fields[fields$selected, , drop = FALSE]
  dropped <- fields$field[!fields$selected]
  others <- if (select$rest) setdiff(schema$fields$name, fields$field) else character()
  # The columns that are known to be kept, in their new order.
  if (select$reorder) {
    before <- sum(fields$selected & seq_len(nrow(fields)) < select$rest_at)
    old <- append(listed$field, others, after = min(before, nrow(listed)))
  } else {
    known <- schema$fields$name
    old <- c(known[known %in% c(listed$field, others)], setdiff(listed$field, known))
  }
  new <- old
  renamed <- match(old, listed$field)
  new[!is.na(renamed)] <- listed$new[renamed[!is.na(renamed)]]
  if (anyDuplicated(new)) {
    ctx$todo("Two fields would both be called ", new[anyDuplicated(new)], ". Rename one of them.")
  }

  open <- !schema$complete && select$rest
  same_name <- old == new
  pairs <- ifelse(same_name, r_name(old), named(new, r_name(old)))
  reordered <- select$reorder && !identical(old, schema$fields$name[schema$fields$name %in% old])

  if (ctx$tidy) {
    code <- if (length(changes)) r_call("mutate", named(names(changes), unlist(changes)))
    if (open && select$reorder && nrow(listed) > 0L) {
      code <- c(code, r_call("select", c(pairs, "everything()", if (length(dropped)) paste0("-", r_name(dropped)))))
    } else if (open || (!reordered && length(old) == nrow(schema$fields))) {
      if (any(!same_name)) code <- c(code, r_call("rename", pairs[!same_name]))
      if (length(dropped)) code <- c(code, r_call("select", paste0("-", r_name(dropped))))
    } else if (all(same_name) && !reordered && schema$complete && length(dropped) < length(old) && select$rest) {
      code <- c(code, r_call("select", paste0("-", r_name(dropped))))
    } else {
      code <- c(code, r_call("select", pairs))
    }
  } else {
    code <- vapply(names(changes), function(n) dt_set(var, n, changes[[n]]), "", USE.NAMES = FALSE)
    if (open) {
      if (length(dropped)) code <- c(code, drop_columns(var, dropped))
      if (any(!same_name)) code <- c(code, r_call("setnames", c(var, r_strings(old[!same_name]), r_strings(new[!same_name]))))
      if (select$reorder && nrow(listed)) code <- c(code, r_call("setcolorder", c(var, r_strings(new))))
    } else if (!reordered && length(old) == nrow(schema$fields)) {
      if (any(!same_name)) code <- c(code, r_call("setnames", c(var, r_strings(old[!same_name]), r_strings(new[!same_name]))))
    } else if (all(same_name) && !reordered && schema$complete && length(dropped) < length(old) && select$rest) {
      code <- c(code, drop_columns(var, dropped))
    } else {
      code <- c(code, paste0(var, " <- ", var, "[, ", r_call(".", pairs), "]"))
    }
  }

  at <- match(old, schema$fields$name)
  kept <- schema$fields[at, , drop = FALSE]
  kept$type[is.na(at)] <- schema$default
  kept$size[is.na(at)] <- Inf
  kept$whole[is.na(at)] <- FALSE
  kept$name <- new
  rownames(kept) <- NULL
  schema$fields <- kept
  if (!select$rest) schema$complete <- TRUE
  list(code = code, schema = schema)
}

convert_select <- function(tool, ctx, inputs) {
  source <- inputs[[1L]]
  done <- select_code(read_select(tool$config), tool$var, ctx)
  code <- if (ctx$tidy) {
    pipe(tool$var, source$var, done$code)
  } else {
    c(paste0(tool$var, " <- copy(", source$var, ")"), done$code)
  }
  list(code = code, outputs = list(Output = output(tool$var, done$schema)))
}

# Reads an expression and never fails: what cannot be read becomes a TODO.
translate_text <- function(text, ctx, condition = FALSE) {
  tryCatch(
    {
      ast <- parse_expression(text)
      ctx$assume("null")
      if (condition) translate_condition(ast, ctx) else translate(ast, ctx)
    },
    yxmd_expression_error = function(e) {
      ctx$todo("The expression could not be read. ", conditionMessage(e), ".")
      piece("ax_todo(\"an expression that could not be read\")", scalar = TRUE)
    }
  )
}

alteryx_comment <- function(text) {
  paste("# Alteryx:", shorten(one_line(text)))
}

# Turns the settings of a basic filter into an expression.
simple_filter <- function(config, ctx) {
  field <- xml_value(config, "./Simple/Field", "")
  operator <- xml_value(config, "./Simple/Operator", "")
  operand <- xml_value(config, "./Simple/Operands/Operand", "")
  type <- ctx$find_field(field)$type
  name <- list(type = "field", value = field, args = list())
  number <- suppressWarnings(as.numeric(operand))
  value <- if (type %in% c("num", "int") && !is.na(number)) {
    list(type = "number", value = number, args = list())
  } else {
    list(type = "string", value = operand, args = list())
  }
  call <- function(fun, ...) list(type = "call", value = fun, args = list(...))
  not <- function(x) list(type = "not", args = list(x))
  key <- tolower(gsub("[^A-Za-z=!<>]", "", operator))
  ast <- switch(key,
    "=" = , "==" = , "!=" = , "<" = , "<=" = , ">" = , ">=" = list(
      type = "binary", op = if (key == "=") "==" else key, args = list(name, value)
    ),
    isnull = call("IsNull", name),
    isnotnull = not(call("IsNull", name)),
    isempty = call("IsEmpty", name),
    isnotempty = not(call("IsEmpty", name)),
    contains = call("Contains", name, value),
    notcontains = , doesnotcontain = not(call("Contains", name, value)),
    istrue = name,
    isfalse = not(name)
  )
  list(ast = ast, text = trimws(paste0("[", field, "] ", operator, " ", operand)))
}

convert_filter <- function(tool, ctx, inputs) {
  source <- inputs[[1L]]
  config <- tool$config
  if (identical(tolower(xml_value(config, "./Mode", "Custom")), "simple")) {
    basic <- simple_filter(config, ctx)
    text <- basic$text
    if (is.null(basic$ast)) {
      ctx$todo("The basic filter \"", text, "\" is not supported.")
      test <- piece("ax_todo(\"basic filter\")", scalar = TRUE)
    } else {
      ctx$assume("null")
      test <- translate_condition(basic$ast, ctx)
    }
  } else {
    text <- xml_value(config, "./Expression", "")
    test <- translate_text(text, ctx, condition = TRUE)
  }
  if (grepl("==|%in%", test$code)) ctx$assume("text")

  yes <- paste0(tool$var, "_true")
  no <- paste0(tool$var, "_false")
  use_yes <- tool$uses("True")
  use_no <- tool$uses("False")
  code <- alteryx_comment(text)
  if (use_yes && use_no) {
    # Work out the condition once, and use it for both outputs.
    check <- paste0(tool$var, "_test")
    strict <- no_null(test, ctx)$code
    if (ctx$tidy) {
      code <- c(
        code,
        pipe(check, source$var, c(r_call("mutate", paste(".keep_row =", strict)), "pull(.keep_row)")),
        pipe(yes, source$var, paste0("filter(", check, ")")),
        pipe(no, source$var, paste0("filter(!", check, ")"))
      )
    } else {
      if (test$scalar) strict <- paste0("rep(", strict, ", .N)")
      code <- c(
        code,
        paste0(check, " <- ", source$var, "[, ", strict, "]"),
        paste0(yes, " <- ", source$var, "[", check, "]"),
        paste0(no, " <- ", source$var, "[!", check, "]")
      )
    }
  } else {
    var <- if (use_yes) yes else no
    rows <- if (use_yes) {
      test$code
    } else {
      strict <- no_null(test, ctx)
      paste0("!", wrap(strict, 90))
    }
    if (ctx$tidy) {
      code <- c(code, pipe(var, source$var, r_call("filter", rows)))
    } else {
      if (test$scalar) rows <- paste0("rep(", rows, ", .N)")
      # data.table reads a single name as a variable, unless it is in brackets.
      if (grepl("^!?(`([^`\\\\]|\\\\.)*`|[A-Za-z0-9._]+)$", rows)) rows <- paste0("(", rows, ")")
      body <- if (grepl("\n", rows)) paste0("[\n", indent(rows), "\n]") else paste0("[", rows, "]")
      code <- c(code, paste0(var, " <- ", source$var, body))
    }
  }
  list(code = code, outputs = list(
    True = output(yes, source$schema), False = output(no, source$schema)
  ))
}

convert_formula <- function(tool, ctx, inputs) {
  source <- inputs[[1L]]
  formulas <- xml_table(
    tool$config, "./FormulaFields/FormulaField",
    c("expression", "field", "size", "type", "enabled")
  )
  off <- tolower(formulas$enabled) %in% "false"
  if (any(off)) {
    ctx$note("Skipped formulas that are switched off: ", paste(formulas$field[off], collapse = ", "), ".")
  }
  formulas <- formulas[!off, , drop = FALSE]

  comments <- character()
  steps <- character()
  for (i in seq_len(nrow(formulas))) {
    # Alteryx runs the formulas in order, and later ones see earlier results.
    at <- find_name(formulas$field[i], ctx$schema$fields$name)
    name <- if (is.na(at)) formulas$field[i] else ctx$schema$fields$name[at]
    value <- translate_text(formulas$expression[i], ctx)
    if (startsWith(value$code, "ax_todo(")) {
      value$type <- "unknown"
    } else if (!is.na(formulas$type[i]) && formulas$type[i] != "") {
      value <- convert_type(value, formulas$type[i], formulas$size[i], ctx)
    } else if (value$type == "null") {
      value$code <- "NA"
    }
    ctx$schema <- schema_set(ctx$schema, name, value)
    comments <- c(comments, paste0("# Alteryx: [", one_line(name), "] = ", shorten(one_line(formulas$expression[i]))))
    steps <- c(steps, if (ctx$tidy) named(name, value$code) else dt_set(tool$var, name, value$code))
  }
  if (any(ctx$schema$fields$type == "datetime")) ctx$assume("datetime")
  check_names(formulas$field, ctx)
  code <- if (ctx$tidy) {
    c(comments, pipe(tool$var, source$var, if (length(steps)) mutate_call(steps)))
  } else {
    lines <- as.vector(rbind(comments, steps))
    c(paste0(tool$var, " <- copy(", source$var, ")"), lines)
  }
  list(code = code, outputs = list(Output = output(tool$var, ctx$schema)))
}

# These column names would be read as settings of mutate() or summarise().
check_names <- function(names, ctx) {
  bad <- intersect(names, c(".by", ".keep", ".before", ".after", ".groups", ".data"))
  if (ctx$tidy && length(bad) > 0L) {
    ctx$todo("dplyr cannot create a column with the name ", bad[1L], ". Use another name.")
  }
}

# One formula per line, because the order of the formulas matters.
mutate_call <- function(steps) {
  if (length(steps) == 1L) r_call("mutate", steps) else r_call("mutate", steps, width = 0L)
}

convert_sort <- function(tool, ctx, inputs) {
  source <- inputs[[1L]]
  keys <- xml_table(tool$config, "./SortInfo/Field", c("field", "order"))
  locale <- xml2::xml_attr(xml2::xml_find_first(tool$config, "./SortInfo"), "locale")
  dictionary <- !is.na(locale) && !locale %in% c("", "0")
  if (nrow(keys) == 0L) {
    ctx$note("No sort fields are set, so the order does not change.")
    return(list(
      code = paste(tool$var, "<-", source$var),
      outputs = list(Output = output(tool$var, source$schema))
    ))
  }
  ctx$assume("sort", if (dictionary) "dictionary")
  terms <- order_terms(keys$field, ctx, tolower(keys$order) %in% c("descending", "desc"), dictionary)
  code <- if (ctx$tidy) {
    pipe(tool$var, source$var, r_call("arrange", terms))
  } else {
    paste0(tool$var, " <- ", source$var, "[", r_call("order", terms), "]")
  }
  list(code = code, outputs = list(Output = output(tool$var, source$schema)))
}

convert_unique <- function(tool, ctx, inputs) {
  source <- inputs[[1L]]
  keys <- xml_table(tool$config, "./UniqueFields/Field", "field")$field
  if (length(keys) == 0L) {
    ctx$unsupported("No unique fields are set.")
    return(NULL)
  }
  keys <- actual_names(keys, ctx)
  ctx$assume("unique")
  first <- tool$var
  again <- paste0(tool$var, "_duplicates")
  sorted <- arrange_step(keys, ctx)
  code <- character()
  if (ctx$tidy) {
    if (tool$uses("Unique")) {
      code <- pipe(first, source$var, c(
        r_call("distinct", c(r_name(keys), ".keep_all = TRUE")), sorted
      ))
    }
    if (tool$uses("Duplicates")) {
      code <- c(code, pipe(again, source$var, c(
        paste0("filter(duplicated(", r_call("pick", r_name(keys)), "))"), sorted
      )))
    }
  } else {
    if (tool$uses("Unique")) {
      code <- paste0(first, " <- unique(", source$var, ", by = ", r_strings(keys), ")", sorted)
    }
    if (tool$uses("Duplicates")) {
      code <- c(code, paste0(
        again, " <- ", source$var, "[duplicated(", source$var, ", by = ", r_strings(keys), ")]", sorted
      ))
    }
  }
  list(code = code, outputs = list(
    Unique = output(first, source$schema), Duplicates = output(again, source$schema)
  ))
}

convert_sample <- function(tool, ctx, inputs) {
  source <- inputs[[1L]]
  mode <- xml_value(tool$config, "./Mode", "First")
  n <- suppressWarnings(as.numeric(xml_value(tool$config, "./N", "1")))
  groups <- xml_table(tool$config, "./GroupFields/Field", c("name", "field"))
  groups <- ifelse(is.na(groups$name), groups$field, groups$name)
  groups <- if (length(groups)) actual_names(groups, ctx) else character()
  mode <- tolower(mode)
  if (is.na(n) || !mode %in% c("first", "last", "skip", "sample", "random", "npercent")) {
    ctx$unsupported("The sampling mode \"", mode, "\" is not supported.")
    return(NULL)
  }
  if (mode == "random") {
    ctx$note("Rows are picked at random, so the result differs from Alteryx and between runs.")
  }
  if (mode == "npercent") {
    ctx$note("The number of rows for a percentage is rounded up. Alteryx does not document this.")
  }
  count <- r_number(n)
  # The position of a row in its group and, for some modes, the group size.
  if (ctx$tidy) {
    test <- switch(mode,
      first = paste("row_number() <=", count),
      last = paste("row_number() > n() -", count),
      skip = paste("row_number() >", count),
      sample = paste("(row_number() - 1) %%", count, "== 0"),
      random = paste("runif(n()) < 1 /", count),
      npercent = paste("row_number() <= ceiling(n() *", count, "/ 100)")
    )
    by <- if (length(groups)) paste(".by =", r_vector(r_name(groups)))
    code <- pipe(tool$var, source$var, r_call("filter", c(test, by)))
  } else {
    columns <- paste(r_name(groups), collapse = ", ")
    row <- if (length(groups)) paste0("rowid(", columns, ")") else "seq_len(.N)"
    test <- switch(mode,
      first = paste(row, "<=", count),
      last = if (length(groups)) {
        # Counting from the end: reverse, number the rows, and reverse back.
        paste0("rev(rowid(", paste0("rev(", r_name(groups), ")", collapse = ", "), ")) <= ", count)
      } else {
        paste("seq_len(.N) > .N -", count)
      },
      skip = paste(row, ">", count),
      sample = paste0("(", row, " - 1) %% ", count, " == 0"),
      random = paste("runif(.N) < 1 /", count),
      npercent = paste("seq_len(.N) <= ceiling(.N *", count, "/ 100)")
    )
    if (mode == "npercent" && length(groups)) {
      # Group sizes, in the original row order.
      test <- paste0(row, " <= ceiling(", tool$var, "_size * ", count, " / 100)")
      code <- c(
        paste0(tool$var, "_size <- ", source$var, "[, .(row = .I, size = .N), by = .(", columns, ")][order(row), size]"),
        paste0(tool$var, " <- ", source$var, "[", test, "]")
      )
    } else {
      code <- paste0(tool$var, " <- ", source$var, "[", test, "]")
    }
  }
  list(code = code, outputs = list(Output = output(tool$var, source$schema)))
}

convert_record_id <- function(tool, ctx, inputs) {
  source <- inputs[[1L]]
  config <- tool$config
  name <- xml_value(config, "./FieldName", "RecordID")
  start <- suppressWarnings(as.numeric(xml_value(config, "./StartValue", "1")))
  if (is.na(start)) start <- 1
  type <- xml_value(config, "./FieldType", "Int32")
  size <- suppressWarnings(as.integer(xml_value(config, "./FieldSize", "6")))
  last <- identical(xml_value(config, "./Position", "0"), "1")
  if (length(xml2::xml_find_all(config, "./GroupFields/Field")) > 0L) {
    ctx$todo("Numbering per group is not supported. All rows are numbered in one series.")
  }
  exists <- !is.na(find_name(name, ctx$schema$fields$name))
  if (exists) {
    ctx$todo("The field ", name, " already exists and is overwritten.")
  }
  row <- if (ctx$tidy) "row_number()" else "seq_len(.N)"
  value <- if (start == 1) row else paste(row, if (start < 1) "-" else "+", r_number(abs(start - 1)))
  is_text <- field_type(type)$type == "str"
  if (is_text) {
    # Alteryx fills text IDs with leading zeros.
    value <- paste0("formatC(", value, ", width = ", size, ", flag = \"0\", format = \"d\")")
  }
  new <- piece("", if (is_text) "str" else "int", whole = !is_text, size = if (is_text) size else Inf)
  schema <- schema_set(ctx$schema, name, new)
  if (!last) {
    at <- match(name, schema$fields$name)
    schema$fields <- schema$fields[c(at, setdiff(seq_len(nrow(schema$fields)), at)), ]
  }
  code <- if (ctx$tidy) {
    pipe(tool$var, source$var, c(
      r_call("mutate", c(named(name, value), if (!last && !exists) ".before = 1")),
      if (!last && exists) r_call("relocate", r_name(name))
    ))
  } else {
    c(
      paste0(tool$var, " <- copy(", source$var, ")"),
      dt_set(tool$var, name, value),
      if (!last) paste0("setcolorder(", tool$var, ", ", r_string(name), ")")
    )
  }
  list(code = code, outputs = list(Output = output(tool$var, schema)))
}

# Join and union ------------------------------------------------------------

convert_join <- function(tool, ctx, inputs) {
  config <- tool$config
  left <- inputs$Left
  right <- inputs$Right
  by_position <- is_true(xml2::xml_attr(config, "joinByRecordPos"))
  key_names <- function(side, schema) {
    raw <- xml_table(config, paste0("./JoinInfo[@connection='", side, "']/Field"), "field")$field
    ctx$schema <- schema
    list(names = actual_names(raw, ctx), types = vapply(raw, function(n) schema_field(schema, n)$type, ""))
  }
  left_key <- key_names("Left", left$schema)
  right_key <- key_names("Right", right$schema)
  keys <- length(left_key$names)
  if (!by_position && (keys == 0L || keys != length(right_key$names))) {
    ctx$unsupported("The join fields are not set for both sides.")
    return(NULL)
  }
  if (!by_position) {
    differ <- left_key$types != right_key$types & left_key$types != "unknown" & right_key$types != "unknown" &
      !(left_key$types %in% c("num", "int") & right_key$types %in% c("num", "int"))
    if (any(differ)) {
      ctx$todo("The join fields ", left_key$names[differ][1L], " and ", right_key$names[differ][1L], " have different types.")
    }
    ctx$assume("join")
    odd <- grep("[`<>=]", c(left_key$names, right_key$names), value = TRUE)
    if (!ctx$tidy && length(odd) > 0L) {
      ctx$todo("data.table cannot join on the field name ", odd[1L], ". Rename it before the join.")
    }
  }

  joined <- join_schema(left$schema, right$schema, right_key$names, left_key$names)
  known <- left$schema$complete && right$schema$complete
  clash <- joined$clash
  vars <- c(Join = tool$var, Left = paste0(tool$var, "_left_only"), Right = paste0(tool$var, "_right_only"))
  code <- character()

  if (by_position) {
    size <- paste0(tool$var, "_rows")
    code <- paste0(size, " <- min(nrow(", left$var, "), nrow(", right$var, "))")
  }
  if (tool$uses("Join")) {
    ctx$schema <- joined$schema
    select <- join_select(config, left$schema, right$schema, joined, left_key$names)
    done <- select_code(select, vars[["Join"]], ctx)
    if (length(clash) || !known) ctx$assume("rename")
    ctx$schema <- left$schema
    sorted <- if (!by_position) arrange_step(left_key$names, ctx)
    build <- if (ctx$tidy) join_tidyverse else join_data_table
    code <- c(code, build(
      vars[["Join"]], left, right, left_key$names, right_key$names,
      clash, known, by_position, sorted, done$code, tool
    ))
    joined$schema <- done$schema
  }
  for (side in c("Left", "Right")) {
    if (!tool$uses(side)) next
    mine <- if (side == "Left") left else right
    other <- if (side == "Left") right else left
    my_key <- if (side == "Left") left_key$names else right_key$names
    other_key <- if (side == "Left") right_key$names else left_key$names
    ctx$schema <- mine$schema
    sorted <- if (!by_position) arrange_step(my_key, ctx)
    if (by_position) {
      rest <- if (ctx$tidy) {
        pipe(vars[[side]], mine$var, paste0("filter(row_number() > ", size, ")"))
      } else {
        paste0(vars[[side]], " <- ", mine$var, "[seq_len(.N) > ", size, "]")
      }
    } else if (ctx$tidy) {
      rest <- pipe(vars[[side]], mine$var, c(
        r_call("anti_join", c(other$var, join_by_code(my_key, other_key))), sorted
      ))
    } else {
      rest <- paste0(
        vars[[side]], " <- ", mine$var, "[!", other$var, ", on = ", on_code(my_key, other_key), "]", sorted
      )
    }
    code <- c(code, rest)
  }
  list(code = code, outputs = list(
    Join = output(vars[["Join"]], joined$schema),
    Left = output(vars[["Left"]], left$schema),
    Right = output(vars[["Right"]], right$schema)
  ))
}

join_by_code <- function(left, right) {
  pairs <- ifelse(left == right, r_name(left), paste(r_name(left), "==", r_name(right)))
  paste("by =", r_call("join_by", pairs))
}

on_code <- function(mine, other) {
  if (all(mine == other)) r_strings(mine) else paste0("c(", paste(named(mine, r_string(other)), collapse = ", "), ")")
}

# All columns of the left table, then all columns of the right table. A right
# column with a name that the left table also has gets the prefix "Right_".
join_schema <- function(left, right, right_keys, left_keys) {
  left_names <- union(left$fields$name, left_keys)
  right_names <- union(right$fields$name, right_keys)
  clash <- right_names[tolower(right_names) %in% tolower(left_names)]
  rows <- function(schema, names) {
    out <- lapply(names, function(n) as.data.frame(schema_field(schema, n), stringsAsFactors = FALSE))
    do.call(rbind, c(list(new_schema()$fields), out))
  }
  right_rows <- rows(right, right_names)
  is_clash <- right_rows$name %in% clash
  right_rows$name[is_clash] <- paste0("Right_", right_rows$name[is_clash])
  schema <- new_schema(complete = left$complete && right$complete)
  if (left$default == right$default) schema$default <- left$default
  schema$fields <- rbind(rows(left, left_names), right_rows)
  list(schema = schema, clash = clash, right_names = stats::setNames(right_rows$name, right_names))
}

# Reads the Select settings of a Join, with names as they are after the join.
join_select <- function(config, left, right, joined, left_keys) {
  settings <- xml2::xml_find_first(
    config, "./SelectConfiguration/Configuration[@outputConnection='Join']"
  )
  if (is.na(settings)) {
    settings <- xml2::xml_find_first(config, "./SelectConfiguration/Configuration")
  }
  if (is.na(settings)) {
    settings <- xml2::read_xml("<Configuration/>")
  }
  select <- read_select(settings)
  fields <- select$fields
  for (i in seq_len(nrow(fields))) {
    name <- fields$field[i]
    side <- fields$input[i]
    if (is.na(side)) {
      # Without this attribute, the prefix of the name tells the side.
      is_left <- !is.na(find_name(name, left$fields$name))
      side <- if (startsWith(name, "Right_") && !is_left) "Right_" else "Left_"
    }
    if (side == "Left_") {
      short <- sub("^Left_", "", name)
      if (is.na(find_name(name, left$fields$name)) || !left$complete) name <- short
      fields$field[i] <- name
    } else {
      short <- sub("^Right_", "", name)
      after <- joined$right_names[find_name(short, names(joined$right_names))]
      if (is.na(after)) {
        prefixed <- identical(fields$rename[i], paste0("Right_", short))
        after <- if (prefixed) paste0("Right_", short) else short
      }
      fields$field[i] <- unname(after)
    }
  }
  select$fields <- fields
  select
}

join_tidyverse <- function(var, left, right, left_keys, right_keys, clash, known,
                           by_position, sorted, selected, tool) {
  fresh <- paste0("rename(", paste(named(paste0("Right_", clash), r_name(clash)), collapse = ", "), ")")
  if (by_position) {
    ready <- paste0(tool$var, "_right")
    step <- if (known) {
      if (length(clash)) fresh
    } else {
      paste0("rename_with(~ paste0(\"Right_\", .x), any_of(names(", left$var, ")))")
    }
    size <- paste0(tool$var, "_rows")
    return(c(
      pipe(ready, right$var, c(step, paste0("slice_head(n = ", size, ")"))),
      pipe(var, left$var, c(
        paste0("slice_head(n = ", size, ")"), paste0("bind_cols(", ready, ")"), selected
      ))
    ))
  }
  if (known) {
    ready <- if (length(clash)) paste0(tool$var, "_right") else right$var
    names_now <- ifelse(right_keys %in% clash, paste0("Right_", right_keys), right_keys)
    join <- r_call("inner_join", c(
      ready, join_by_code(left_keys, names_now),
      "keep = TRUE", "relationship = \"many-to-many\""
    ))
    return(c(
      if (length(clash)) pipe(ready, right$var, fresh),
      pipe(var, left$var, c(join, sorted, selected))
    ))
  }
  # The columns are only known at run time, so mark the clashing ones first.
  join <- r_call("inner_join", c(
    right$var, join_by_code(left_keys, right_keys), "keep = TRUE",
    "relationship = \"many-to-many\"", "suffix = c(\"\", \"<right>\")"
  ))
  pipe(var, left$var, c(
    join,
    "rename_with(~ paste0(\"Right_\", sub(\"<right>$\", \"\", .x)), ends_with(\"<right>\"))",
    sorted, selected
  ))
}

join_data_table <- function(var, left, right, left_keys, right_keys, clash, known,
                            by_position, sorted, selected, tool) {
  ready <- paste0(tool$var, "_right")
  if (known) {
    prepare <- if (length(clash)) {
      c(
        paste0(ready, " <- copy(", right$var, ")"),
        r_call("setnames", c(ready, r_strings(clash), r_strings(paste0("Right_", clash))))
      )
    } else {
      ready <- right$var
      NULL
    }
    key_after <- ifelse(right_keys %in% clash, paste0("Right_", right_keys), right_keys)
    names_now <- r_strings(key_after)
    new_keys <- if (length(key_after) == 1L) r_name(key_after) else names_now
  } else {
    names_now <- paste0(tool$var, "_keys")
    new_keys <- paste0("(", names_now, ")")
    prepare <- c(
      paste0(ready, " <- copy(", right$var, ")"),
      paste0("shared <- intersect(names(", right$var, "), names(", left$var, "))"),
      paste0("setnames(", ready, ", shared, paste0(\"Right_\", shared))"),
      if (!by_position) {
        paste0(names_now, " <- names(", ready, ")[match(", r_strings(right_keys), ", names(", right$var, "))]")
      }
    )
  }
  if (by_position) {
    size <- paste0(tool$var, "_rows")
    return(c(
      prepare,
      paste0(var, " <- cbind(", left$var, "[seq_len(", size, ")], ", ready, "[seq_len(", size, ")])"),
      selected
    ))
  }
  key_values <- if (length(left_keys) == 1L) r_name(left_keys) else paste0(".(", paste(r_name(left_keys), collapse = ", "), ")")
  c(
    prepare,
    paste0(var, " <- ", r_call("merge", c(
      left$var, ready, paste("by.x =", r_strings(left_keys)), paste("by.y =", names_now),
      "sort = FALSE", "allow.cartesian = TRUE"
    )), sorted),
    "# merge() drops the right-hand join fields. Alteryx keeps them.",
    paste0(var, "[, ", new_keys, " := ", key_values, "]"),
    paste0("setcolorder(", var, ", c(names(", left$var, "), names(", ready, ")))"),
    selected
  )
}

convert_union <- function(tool, ctx, inputs) {
  config <- tool$config
  mode <- xml_value(config, "./Mode", "ByName")
  if (!mode %in% c("ByName", "ByPos", "ByPosition")) {
    ctx$unsupported("A Union with manually arranged columns is not supported.")
    return(NULL)
  }
  if (xml_flag(config, "./SetOutputOrder")) {
    ctx$todo("The specific output order is not converted. Rows follow the order of the connections.")
  }
  subset <- identical(tolower(xml_value(config, "./ByName_OutputMode", "All")), "subset")
  vars <- vapply(inputs, `[[`, "", "var")
  schemas <- lapply(inputs, `[[`, "schema")
  complete <- all(vapply(schemas, `[[`, logical(1), "complete"))
  prepare <- character()

  if (mode == "ByName") {
    names <- unique(unlist(lapply(schemas, function(s) s$fields$name)))
    if (subset) {
      names <- Reduce(intersect, lapply(schemas, function(s) s$fields$name))
    }
    merged <- union_types(names, schemas, vars, ctx, by_position = FALSE)
  } else {
    if (subset) ctx$todo("Keeping only the shared columns is not supported for a Union by position.")
    longest <- which.max(vapply(schemas, function(s) nrow(s$fields), 1L))
    names <- schemas[[1L]]$fields$name
    extra <- schemas[[longest]]$fields$name
    if (length(extra) > length(names)) names <- make.unique(c(names, extra[-seq_along(names)]), sep = "")
    merged <- union_types(names, schemas, vars, ctx, by_position = TRUE)
  }
  prepare <- merged$code
  vars <- merged$vars

  if (ctx$tidy) {
    if (mode == "ByName") {
      code <- if (subset) {
        c(
          paste0("shared <- Reduce(intersect, list(", paste0("names(", vars, ")", collapse = ", "), "))"),
          pipe(tool$var, r_call("bind_rows", vars), "select(all_of(shared))")
        )
      } else {
        paste(tool$var, "<-", r_call("bind_rows", vars))
      }
    } else {
      code <- pipe(tool$var, r_call("list", vars), c("ax_match_positions()", "bind_rows()"))
    }
  } else {
    tables <- r_call("list", vars)
    if (mode == "ByName") {
      code <- if (subset) {
        c(
          paste0("shared <- Reduce(intersect, list(", paste0("names(", vars, ")", collapse = ", "), "))"),
          paste0(tool$var, " <- rbindlist(", tables, ", use.names = TRUE, fill = TRUE)[, shared, with = FALSE]")
        )
      } else {
        paste0(tool$var, " <- rbindlist(", tables, ", use.names = TRUE, fill = TRUE)")
      }
    } else {
      code <- paste0(tool$var, " <- rbindlist(ax_match_positions(", tables, "), use.names = TRUE, fill = TRUE)")
    }
  }
  schema <- merged$schema
  schema$complete <- complete
  if (all(vapply(schemas, `[[`, "", "default") == "str")) schema$default <- "str"
  list(code = c(prepare, code), outputs = list(Output = output(tool$var, schema)))
}

# Finds the type of each column, and turns columns to text when the tables do
# not agree.
union_types <- function(names, schemas, vars, ctx, by_position) {
  rows <- new_schema()$fields
  change <- rep(list(character()), length(vars))
  for (i in seq_along(names)) {
    found <- lapply(schemas, function(s) {
      at <- if (by_position) i else match(names[i], s$fields$name)
      if (is.na(at) || at > nrow(s$fields)) NULL else as.list(s$fields[at, ])
    })
    has <- which(!vapply(found, is.null, logical(1)))
    types <- vapply(found[has], `[[`, "", "type")
    type <- if (length(unique(types)) == 1L) {
      types[1L]
    } else if (all(types %in% c("num", "int"))) {
      "num"
    } else if ("unknown" %in% types) {
      "unknown"
    } else {
      ctx$todo("The column ", names[i], " has different types in the tables. It is combined as text.")
      for (k in has[types != "str"]) change[[k]] <- c(change[[k]], found[[k]]$name)
      "str"
    }
    rows[i, ] <- list(
      names[i], type, max(vapply(found[has], `[[`, 1, "size")),
      all(vapply(found[has], `[[`, TRUE, "whole"))
    )
  }
  code <- character()
  for (k in which(lengths(change) > 0L)) {
    new <- paste0(vars[k], "_text")
    text <- paste0("ax_to_string(", r_name(change[[k]]), ")")
    code <- c(code, if (ctx$tidy) {
      pipe(new, vars[k], r_call("mutate", named(change[[k]], text)))
    } else {
      c(paste0(new, " <- copy(", vars[k], ")"), mapply(dt_set, new, change[[k]], text, USE.NAMES = FALSE))
    })
    vars[k] <- new
  }
  schema <- new_schema()
  schema$fields <- rows
  list(code = code, vars = vars, schema = schema)
}

# Summarize -----------------------------------------------------------------

convert_summarize <- function(tool, ctx, inputs) {
  source <- inputs[[1L]]
  nodes <- xml2::xml_find_all(tool$config, "./SummarizeFields/SummarizeField")
  actions <- xml_table(tool$config, "./SummarizeFields/SummarizeField", c("field", "action", "rename"))
  if (nrow(actions) == 0L) {
    ctx$unsupported("No summarize actions are set.")
    return(NULL)
  }
  missing <- is.na(actions$rename) | actions$rename == ""
  actions$rename[missing] <- paste0(actions$action, "_", actions$field)[missing]
  if (anyDuplicated(actions$rename)) {
    ctx$todo("Two results are both called ", actions$rename[anyDuplicated(actions$rename)], ". Rename one of them.")
  }
  is_group <- actions$action == "GroupBy"
  groups <- actual_names(actions$field[is_group], ctx)
  results <- lapply(which(!is_group), function(i) {
    summary_piece(actions$action[i], ctx$find_field(actions$field[i]), nodes[[i]], ctx)
  })
  if (length(results)) ctx$assume("summarize")
  new <- actions$rename[!is_group]
  code_of <- vapply(results, `[[`, "", "code")
  check_names(new, ctx)

  schema <- new_schema()
  k <- 0L
  for (i in seq_len(nrow(actions))) {
    if (is_group[i]) {
      field <- ctx$find_field(actions$field[i])
      value <- piece("", field$type, whole = field$whole, size = field$size)
    } else {
      k <- k + 1L
      value <- results[[k]]
    }
    schema <- schema_set(schema, actions$rename[i], value)
  }

  sorted <- arrange_step(groups, ctx)
  # Columns in the order of the tool settings, with their new names.
  final <- actions$rename
  from <- final
  from[is_group] <- groups
  if (ctx$tidy) {
    # summarise() sees results as soon as they exist. When a result has the
    # name of an input column, use another name first.
    risky <- new %in% c(source$schema$fields$name, actions$field)
    temp <- ifelse(risky, paste0(new, "_result"), new)
    from[!is_group] <- temp
    by <- if (length(groups)) paste(".by =", r_vector(r_name(groups)))
    steps <- if (length(new)) {
      r_call("summarise", c(named(temp, code_of), by), width = if (length(new) > 1L) 0L else 72L)
    } else {
      r_call("distinct", r_name(groups))
    }
    natural <- c(groups, temp)
    steps <- c(steps, sorted)
    if (!identical(natural, final)) {
      steps <- c(steps, if (identical(natural, from)) {
        r_call("rename", named(final, r_name(from))[final != from])
      } else {
        r_call("select", ifelse(final == from, r_name(final), named(final, r_name(from))))
      })
    }
    code <- pipe(tool$var, source$var, steps)
  } else {
    by <- if (length(groups)) paste0("by = ", r_call(".", r_name(groups)))
    if (length(new)) {
      body <- r_call(".", named(new, code_of), width = if (length(new) > 1L) 0L else 72L)
      code <- if (grepl("\n", body, fixed = TRUE)) {
        paste0(tool$var, " <- ", source$var, "[, ", body, if (length(by)) paste0(", ", by), "]", sorted)
      } else {
        paste0(tool$var, " <- ", source$var, "[, ", paste(c(body, by), collapse = ", "), "]", sorted)
      }
    } else {
      code <- paste0(
        tool$var, " <- unique(", source$var, "[, ", r_call(".", r_name(groups)), "])", sorted
      )
    }
    changed <- is_group & from != final
    # A group can share its old name with a result, so rename by position.
    if (any(changed)) {
      code <- c(code, r_call("setnames", c(tool$var, r_strings(c(final[is_group], new)))))
    }
    if (!identical(c(final[is_group], new), final)) {
      code <- c(code, r_call("setcolorder", c(tool$var, r_strings(final))))
    }
  }
  list(code = code, outputs = list(Output = output(tool$var, schema)))
}

# The R code for one Summarize action.
summary_piece <- function(action, field, node, ctx) {
  x <- r_name(field$name)
  number <- function(f) piece(paste0("ax_summary(", x, ", ", f, ")"), "num")
  count <- function(code) piece(code, "int", whole = TRUE)
  same <- function(code) piece(code, field$type, whole = field$whole, size = field$size)
  needs_number <- c("Sum", "Avg", "StdDev", "Variance", "Median", "Percentile", "Product")
  if (action %in% needs_number && !field$type %in% c("num", "int", "unknown")) {
    ctx$todo(action, " is used on ", field$name, ", which is not a number.")
  }
  distinct <- function(skip) {
    if (ctx$tidy) {
      paste0("n_distinct(", x, if (skip) ", na.rm = TRUE", ")")
    } else {
      paste0("uniqueN(", x, if (skip) ", na.rm = TRUE", ")")
    }
  }
  if (action %in% c("StdDev", "Variance")) ctx$assume("deviation")
  switch(action,
    Sum = number(if (field$type == "int") "function(v) sum(as.numeric(v))" else "sum"),
    Avg = number("mean"),
    Median = {
      out <- number("median")
      if (field$type == "int") out$code <- paste0("as.numeric(", out$code, ")")
      out
    },
    StdDev = number("sd"),
    Variance = number("var"),
    Product = number("prod"),
    Percentile = {
      percent <- xml_value(node, ".//*[contains(local-name(), 'Percentile')]")
      value <- suppressWarnings(as.numeric(percent))
      if (is.na(value)) {
        ctx$todo("The percentile setting could not be read. The Alteryx default of 50 is used.")
        value <- 50
      }
      ctx$note("Percentile uses linear interpolation (R's default). Alteryx does not document its method.")
      number(paste0("function(v) quantile(v, ", r_number(value / 100), ", names = FALSE)"))
    },
    Min = same(paste0("ax_summary(", x, ", ax_smallest)")),
    Max = same(paste0("ax_summary(", x, ", ax_largest)")),
    Mode = same(paste0("ax_summary(", x, ", ax_most_frequent)")),
    First = same(paste0(x, "[1]")),
    Last = same(if (ctx$tidy) paste0(x, "[n()]") else paste0(x, "[.N]")),
    Count = count(if (ctx$tidy) "n()" else ".N"),
    CountNonNull = count(paste0("sum(!is.na(", x, "))")),
    CountNull = count(paste0("sum(is.na(", x, "))")),
    CountDistinct = count(distinct(FALSE)),
    CountDistinctNonNull = count(distinct(TRUE)),
    CountBlank = count(paste0("sum(is.na(", x, ") | ", x, " == \"\")")),
    CountNonBlank = count(paste0("sum(!is.na(", x, ") & ", x, " != \"\")")),
    Longest = same(paste0("ax_summary(", x, ", function(v) v[which.max(nchar(v))])")),
    Shortest = same(paste0("ax_summary(", x, ", function(v) v[which.min(nchar(v))])")),
    Concat = concatenate_piece(x, node),
    {
      ctx$todo("The Summarize action \"", action, "\" is not supported.")
      piece(paste0("ax_todo(", r_string(paste("Summarize action", action)), ")"), "unknown")
    }
  )
}

concatenate_piece <- function(x, node) {
  setting <- function(name, default) {
    text <- xml_value(node, paste0(".//*[local-name() = '", name, "' or local-name() = 'Concat_", name, "']"), default)
    for (code in names(marks <- c("\\n" = "\n", "\\t" = "\t", "\\r" = "\r", "\\s" = " "))) {
      text <- gsub(code, marks[[code]], text, fixed = TRUE)
    }
    text
  }
  separator <- setting("Separator", ",")
  start <- setting("Start", "")
  end <- setting("End", "")
  piece(r_call("ax_concatenate", c(
    x,
    if (separator != ",") paste("separator =", r_string(separator)),
    if (start != "") paste("start =", r_string(start)),
    if (end != "") paste("end =", r_string(end))
  )), "str")
}
