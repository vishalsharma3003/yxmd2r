# Turns a parsed Alteryx expression into R code.
#
# Every piece of code carries what is known about its value:
#   type      "str", "num", "int", "bool", "date", "datetime", "time", "null"
#             or "unknown" ("int" is a number that R stores as an integer)
#   prec      how tightly the outermost R operator binds (100 = a single term)
#   nullable  whether the value can be NA
#   scalar    TRUE when the value does not depend on the data
#   literal   the constant value, for constants written in the expression
#   whole     TRUE when a number is known to have no decimals
#   size      the largest number of characters a text can have
piece <- function(code, type = "unknown", prec = 100, nullable = TRUE,
                  scalar = FALSE, literal = NULL, whole = FALSE, size = Inf,
                  parts = NULL) {
  list(
    code = code, type = type, prec = prec, nullable = nullable,
    scalar = scalar, literal = literal, whole = whole, size = size, parts = parts
  )
}

prec <- c(or = 20, and = 30, not = 40, compare = 50, sum = 60, product = 70, special = 80, negate = 90)

wrap <- function(x, above) {
  if (x$prec < above) paste0("(", x$code, ")") else x$code
}

is_number <- function(x) x$type %in% c("num", "int")
is_dated <- function(x) x$type %in% c("date", "datetime")
all_scalar <- function(xs) all(vapply(xs, `[[`, logical(1), "scalar"))
any_nullable <- function(xs) any(vapply(xs, `[[`, logical(1), "nullable"))

string_piece <- function(x) {
  piece(r_string(x), "str", nullable = FALSE, scalar = TRUE, literal = x, size = nchar(x))
}
number_piece <- function(x) {
  piece(
    r_number(x), "num", prec = if (x < 0) prec[["negate"]] else 100,
    nullable = FALSE, scalar = TRUE, literal = x, whole = x == trunc(x)
  )
}

whole_functions <- c(
  "ax_length", "ax_find_string", "ax_date_part", "ax_date_diff", "ax_mod",
  "ax_count_words", "ax_regex_count", "ax_char_to_int", "ax_to_integer"
)

# Calls a helper or base function and works out nullability from its arguments.
call_piece <- function(fun, args, type, from = args, nullable = any_nullable(from)) {
  code <- vapply(args, function(a) if (is.list(a)) a$code else a, character(1))
  labels <- names(args)
  if (!is.null(labels)) {
    code <- ifelse(labels == "", code, paste(labels, "=", code))
  }
  piece(
    r_call(fun, code), type,
    nullable = nullable, scalar = all_scalar(from), whole = fun %in% whole_functions
  )
}

# Conversions between types -------------------------------------------------

as_text <- function(x) {
  switch(x$type,
    str = , unknown = x,
    null = piece("NA_character_", "str", scalar = TRUE),
    call_piece("ax_to_string", list(x), "str")
  )
}

as_double <- function(x) {
  if (x$type %in% c("int", "bool")) call_piece("as.numeric", list(x), "num") else x
}

iso_date <- "^[0-9]{4}-[0-9]{2}-[0-9]{2}$"
iso_datetime <- "^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$"

# A date for comparing with `other`, or NULL when `x` is not a date constant.
date_literal <- function(x, type) {
  if (!identical(x$type, "str") || is.null(x$literal)) {
    return(NULL)
  }
  if (grepl(iso_datetime, x$literal) || (type == "datetime" && grepl(iso_date, x$literal))) {
    code <- paste0("as.POSIXct(", r_string(x$literal), ", tz = \"UTC\")")
    return(piece(code, "datetime", nullable = FALSE, scalar = TRUE))
  }
  if (grepl(iso_date, x$literal)) {
    code <- paste0("as.Date(", r_string(x$literal), ")")
    return(piece(code, "date", nullable = FALSE, scalar = TRUE))
  }
  NULL
}

as_datetime_piece <- function(x) {
  if (x$type == "datetime") x else call_piece("ax_to_datetime", list(x), "datetime")
}

# Gives values the same type, as needed for comparisons and IF results.
unify <- function(xs, ctx, what) {
  dated <- vapply(xs, is_dated, logical(1))
  if (any(dated)) {
    type <- if (any(vapply(xs, `[[`, "", "type") == "datetime")) "datetime" else "date"
    xs <- lapply(xs, function(x) {
      literal <- date_literal(x, type)
      if (is.null(literal)) x else literal
    })
  }
  types <- setdiff(unique(vapply(xs, `[[`, "", "type")), "null")
  if (length(types) <= 1L) {
    return(xs)
  }
  if (all(types %in% c("date", "datetime"))) {
    return(lapply(xs, function(x) if (x$type == "null") x else as_datetime_piece(x)))
  }
  if (all(types %in% c("num", "int", "bool"))) {
    return(lapply(xs, as_double))
  }
  if ("unknown" %in% types) {
    return(xs)
  }
  if (any(c("num", "int", "bool") %in% types)) {
    ctx$todo(what, " mixes text or dates with numbers, which Alteryx does not allow. Check this step.")
  }
  lapply(xs, function(x) if (x$type == "null") x else as_text(x))
}

# Converts a value to an Alteryx field type. `size` is the size setting of the
# field: a number of characters, or "19.6" for a FixedDecimal.
convert_type <- function(x, type, size, ctx) {
  target <- field_type(type)
  if (x$type == "null") {
    return(piece(typed_null(target$type), target$type, scalar = TRUE))
  }
  if (target$type == "num") {
    if (is_dated(x) || x$type == "time") {
      ctx$todo("A date is converted to a number. Check this step.")
    }
    if (target$whole) {
      return(if (x$whole || x$type == "int") x else call_piece("ax_to_integer", list(x), "num", nullable = TRUE))
    }
    if (x$type %in% c("str", "unknown")) {
      x <- call_piece("ax_to_number", list(x, keep_nulls = "TRUE"), "num", from = list(x), nullable = TRUE)
    } else if (x$type == "bool") {
      x <- as_double(x)
    }
    digits <- suppressWarnings(as.integer(sub("^[0-9]*[.]?", "", size)))
    if (identical(type, "FixedDecimal") && !x$whole && !is.na(digits)) {
      x <- call_piece("round", list(x, as.character(digits)), "num", from = list(x))
    }
    return(x)
  }
  if (target$type == "str") {
    x <- if (x$type == "unknown") call_piece("ax_to_string", list(x), "str") else as_text(x)
    limit <- text_size(size)
    if (is.finite(limit) && x$size > limit) {
      if (is.null(x$literal)) {
        x <- call_piece("substr", list(x, "1", r_number(limit)), "str", from = list(x))
      } else {
        x <- string_piece(substr(x$literal, 1L, limit))
      }
      x$size <- limit
    }
    return(x)
  }
  if (target$type == "unknown") {
    ctx$todo("The data type ", type, " is not supported.")
    return(x)
  }
  if (x$type == target$type) {
    return(x)
  }
  if (target$type %in% c("date", "datetime")) {
    literal <- date_literal(x, target$type)
    if (!is.null(literal) && literal$type == target$type) {
      return(literal)
    }
  }
  fun <- c(bool = "ax_to_bool", date = "ax_to_date", datetime = "ax_to_datetime")
  call_piece(fun[[target$type]], list(x), target$type, nullable = TRUE)
}

# What an Alteryx data type means for the R code.
field_type <- function(type) {
  whole <- type %in% c("Byte", "Int16", "Int32", "Int64")
  list(
    type = switch(type,
      Byte = , Int16 = , Int32 = , Int64 = , Float = , Double = , FixedDecimal = "num",
      String = , WString = , V_String = , V_WString = , Time = "str",
      Bool = "bool", Date = "date", DateTime = "datetime", "unknown"
    ),
    whole = whole
  )
}

# Sizes of a million characters and more are "no limit" in practice.
text_size <- function(size) {
  size <- suppressWarnings(as.numeric(size))
  if (length(size) != 1L || is.na(size) || size < 1 || size >= 1e6) Inf else size
}

# Expressions ---------------------------------------------------------------

# `truthy` is TRUE where NA and FALSE have the same effect, such as in filter().
# There the code can stay simple. Elsewhere, comparisons must return FALSE for
# nulls as Alteryx does, not NA.
translate <- function(ast, ctx, truthy = FALSE) {
  switch(ast$type,
    number = number_piece(ast$value),
    string = string_piece(expand_constants(ast$value, ctx)),
    logical = piece(as.character(ast$value), "bool", nullable = FALSE, scalar = TRUE),
    field = translate_field(ast$value, ctx),
    negate = {
      inner <- check_number(translate(ast$args[[1L]], ctx), ctx)
      piece(paste0("-", wrap(inner, 90)), "num", prec[["negate"]], inner$nullable, inner$scalar)
    },
    not = translate_not(ast, ctx),
    `in` = translate_in(ast, ctx),
    `if` = translate_if(ast$args, ctx),
    binary = translate_binary(ast, ctx, truthy),
    call = translate_call(ast, ctx, truthy)
  )
}

translate_field <- function(name, ctx) {
  constant <- regmatches(name, regexec("^%?User[.]([^%]*)%?$", name))[[1L]]
  if (length(constant) == 2L && constant[2L] %in% names(ctx$constants)) {
    value <- ctx$constants[[constant[2L]]]
    number <- suppressWarnings(as.numeric(value))
    return(if (is.na(number)) string_piece(value) else number_piece(number))
  }
  if (grepl("^%?(User|Engine|Question)[.]", name)) {
    return(todo_piece(paste0("workflow constant [", name, "]"), ctx))
  }
  if (grepl("^Row[+-][0-9]+:", name) || name == "_CurrentField_") {
    return(todo_piece(paste0("special field [", name, "]"), ctx))
  }
  field <- ctx$find_field(name)
  piece(r_name(field$name), field$type, whole = field$whole, size = field$size)
}

expand_constants <- function(text, ctx) {
  for (name in names(ctx$constants)) {
    text <- gsub(paste0("%User.", name, "%"), ctx$constants[[name]], text, fixed = TRUE)
  }
  if (grepl("%(User|Engine|Question)[.][^%]+%", text)) {
    ctx$todo("The workflow constant in \"", text, "\" has no value here. Replace it by hand.")
  }
  text
}

# Stands in for something that cannot be converted.
todo_piece <- function(what, ctx) {
  ctx$todo("The ", what, " is not supported.")
  piece(paste0("ax_todo(", r_string(what), ")"), "unknown", scalar = TRUE)
}

check_number <- function(x, ctx) {
  if (x$type %in% c("str", "date", "datetime", "time")) {
    ctx$todo("Arithmetic on text or dates (", one_line(x$code), "), which Alteryx does not allow. Check this step.")
  }
  if (x$type == "null") x$code <- "NA_real_"
  x
}

translate_not <- function(ast, ctx) {
  inner <- translate(ast$args[[1L]], ctx, truthy = FALSE)
  if (is_number(inner)) {
    return(piece(paste(wrap(inner, 60), "== 0"), "bool", prec[["compare"]], inner$nullable, inner$scalar))
  }
  piece(paste0("!", wrap(inner, 90)), "bool", prec[["not"]], inner$nullable, inner$scalar)
}

translate_condition <- function(ast, ctx) {
  out <- translate(ast, ctx, truthy = TRUE)
  if (is_number(out)) {
    out <- piece(paste(wrap(out, 60), "!= 0"), "bool", prec[["compare"]], out$nullable, out$scalar)
  } else if (out$type == "null") {
    out <- piece("FALSE", "bool", nullable = FALSE, scalar = TRUE)
  } else if (out$type %in% c("str", "date", "datetime", "time")) {
    ctx$todo("The condition ", one_line(out$code), " is not True or False. Check this step.")
  }
  out
}

# Turns NA into FALSE.
no_null <- function(x, ctx) {
  if (!x$nullable) {
    return(x)
  }
  fun <- if (ctx$style == "tidyverse") "coalesce" else "fcoalesce"
  piece(r_call(fun, c(x$code, "FALSE")), "bool", nullable = FALSE, scalar = x$scalar)
}

translate_binary <- function(ast, ctx, truthy) {
  op <- ast$op
  if (op %in% c("and", "or")) {
    sides <- lapply(ast$args, function(a) {
      side <- translate_condition(a, ctx)
      if (truthy) side else translate_strict(a, ctx, side)
    })
    level <- prec[[op]]
    # Mixed AND and OR get brackets, so that the order is clear to readers.
    code <- vapply(sides, function(s) {
      mixed <- s$prec %in% prec[c("and", "or")] && s$prec != level
      if (mixed) paste0("(", s$code, ")") else s$code
    }, "")
    return(piece(
      join_lines(code[1L], if (op == "and") "&" else "|", code[2L]),
      "bool", level, any_nullable(sides), all_scalar(sides)
    ))
  }
  sides <- lapply(ast$args, translate, ctx = ctx)
  if (op %in% c("==", "!=", "<", "<=", ">", ">=")) {
    return(compare(op, sides[[1L]], sides[[2L]], ctx, truthy))
  }
  if (op == "+") {
    return(add(sides[[1L]], sides[[2L]], ctx))
  }
  sides <- lapply(sides, check_number, ctx = ctx)
  x <- sides[[1L]]
  y <- sides[[2L]]
  if (op == "/") {
    if (is.null(y$literal) || y$literal == 0) {
      return(call_piece("ax_divide", sides, "num", nullable = TRUE))
    }
  }
  level <- if (op == "-") prec[["sum"]] else prec[["product"]]
  piece(
    paste(wrap(x, level), op, wrap(y, level + 1)),
    "num", level, any_nullable(sides), all_scalar(sides),
    whole = op != "/" && x$whole && y$whole
  )
}

# The same condition in a place where NA would not behave like FALSE.
translate_strict <- function(ast, ctx, simple) {
  if (!simple$nullable) simple else ctx$quietly(translate(ast, ctx, truthy = FALSE))
}

join_lines <- function(left, op, right) {
  one <- paste(left, op, right)
  last <- sub("^.*\n", "", left)
  if (nchar(last) + nchar(right) > 72L || grepl("\n", one, fixed = TRUE)) {
    paste0(left, " ", op, "\n", indent(right))
  } else {
    one
  }
}

add <- function(x, y, ctx) {
  types <- c(x$type, y$type)
  if ("str" %in% types || any(types %in% c("date", "datetime", "time"))) {
    if (any(types %in% c("num", "int", "bool"))) {
      ctx$todo("\"+\" joins text with a number, which Alteryx does not allow. Check this step.")
    }
    parts <- c(
      if (is.null(x$parts)) list(x) else x$parts,
      if (is.null(y$parts)) list(y) else y$parts
    )
    parts <- parts[vapply(parts, `[[`, "", "type") != "null"]
    nullable <- all(vapply(parts, `[[`, logical(1), "nullable"))
    if (any_nullable(parts)) {
      out <- call_piece("ax_join_text", parts, "str", nullable = nullable)
    } else {
      out <- call_piece("paste0", lapply(parts, as_text), "str")
    }
    out$parts <- parts
    return(out)
  }
  if (all(types == "unknown") || ("unknown" %in% types && "null" %in% types)) {
    return(call_piece("ax_add", list(x, y), "unknown"))
  }
  sides <- lapply(list(x, y), check_number, ctx = ctx)
  piece(
    paste(sides[[1L]]$code, "+", wrap(sides[[2L]], prec[["sum"]])),
    "num", prec[["sum"]], any_nullable(sides), all_scalar(sides),
    whole = sides[[1L]]$whole && sides[[2L]]$whole
  )
}

compare <- function(op, x, y, ctx, truthy) {
  if (op == "!=") {
    if (!x$nullable && !y$nullable) {
      both <- unify(list(x, y), ctx, "A comparison")
      return(piece(
        paste(wrap(both[[1L]], 60), "!=", wrap(both[[2L]], 60)), "bool",
        prec[["compare"]], FALSE, all_scalar(both)
      ))
    }
    equal <- compare("==", x, y, ctx, truthy = FALSE)
    return(piece(paste0("!", wrap(equal, 90)), "bool", prec[["not"]], FALSE, equal$scalar))
  }
  if (x$type == "null" || y$type == "null") {
    other <- if (x$type == "null") y else x
    if (op %in% c("==", "<=", ">=")) {
      return(call_piece("is.na", list(other), "bool", nullable = FALSE))
    }
    return(piece("FALSE", "bool", nullable = FALSE, scalar = TRUE))
  }

  sides <- unify(list(x, y), ctx, "A comparison")
  x <- sides[[1L]]
  y <- sides[[2L]]
  scalar <- all_scalar(sides)
  both_null <- x$nullable && y$nullable

  if (op == "==") {
    if (both_null) {
      return(call_piece("ax_equal", sides, "bool", nullable = FALSE))
    }
    if (!truthy && x$nullable && y$scalar) {
      return(piece(
        paste(wrap(x, 81), "%in%", wrap(y, 81)), "bool", prec[["special"]], FALSE, scalar
      ))
    }
  } else if (x$type == "str" && y$type == "str") {
    text <- call_piece("ax_compare_text", sides, "num")
    out <- piece(paste(text$code, op, "0"), "bool", prec[["compare"]], text$nullable, scalar)
    if (both_null && op %in% c("<=", ">=")) {
      return(piece(
        paste0(no_null(out, ctx)$code, " | ", call_piece("ax_equal", sides, "bool")$code),
        "bool", prec[["or"]], FALSE, scalar
      ))
    }
    return(if (truthy) out else no_null(out, ctx))
  } else if (both_null && op %in% c("<=", ">=")) {
    fun <- if (op == "<=") "ax_at_most" else "ax_at_least"
    return(call_piece(fun, sides, "bool", nullable = FALSE))
  }
  out <- piece(
    paste(wrap(x, 51), op, wrap(y, 51)), "bool", prec[["compare"]],
    any_nullable(sides), scalar
  )
  if (truthy) out else no_null(out, ctx)
}

translate_in <- function(ast, ctx) {
  items <- lapply(ast$args, translate, ctx = ctx)
  if (length(items) == 1L) {
    return(piece("FALSE", "bool", nullable = FALSE, scalar = TRUE))
  }
  items <- unify(items, ctx, "IN")
  x <- items[[1L]]
  values <- items[-1L]
  constant <- vapply(values, function(v) v$scalar, logical(1))
  if (all(constant)) {
    list_code <- r_vector(vapply(values, `[[`, "", "code"))
    return(piece(
      paste(wrap(x, 81), "%in%", list_code), "bool", prec[["special"]], FALSE, x$scalar
    ))
  }
  # A list that contains fields is checked one value at a time.
  tests <- lapply(values, function(v) compare("==", x, v, ctx, truthy = FALSE))
  piece(
    paste(vapply(tests, function(t) wrap(t, 21), ""), collapse = " | "),
    "bool", prec[["or"]], FALSE, FALSE
  )
}

typed_null <- function(type) {
  switch(type,
    str = "NA_character_", num = , int = "NA_real_", date = "as.Date(NA)",
    datetime = "as.POSIXct(NA, tz = \"UTC\")", "NA"
  )
}

# Builds case_when() or fcase() from conditions and values. The last value is
# the ELSE result. Both functions treat an NA condition as not met, which is
# how Alteryx treats a condition that is Null.
choose <- function(conditions, values, ctx) {
  values <- unify(values, ctx, "IF")
  types <- setdiff(unique(vapply(values, `[[`, "", "type")), "null")
  type <- if (length(types) == 1L) types else if (length(types) == 0L) "null" else "unknown"
  if (length(types) > 1L && all(types %in% c("num", "int"))) type <- "num"
  code <- vapply(values, function(v) if (v$type == "null") typed_null(type) else v$code, "")
  n <- length(conditions)
  nullable <- any_nullable(values)

  if (all_scalar(conditions)) {
    # The condition is the same for all rows.
    out <- code[n + 1L]
    for (i in rev(seq_len(n))) {
      test <- if (conditions[[i]]$nullable) paste0("isTRUE(", conditions[[i]]$code, ")") else conditions[[i]]$code
      out <- paste0("if (", test, ") ", code[i], " else ", out)
    }
    return(piece(paste0("(", out, ")"), type, nullable = nullable, scalar = all_scalar(values)))
  }
  if (ctx$style == "tidyverse") {
    args <- c(
      paste(vapply(conditions, `[[`, "", "code"), "~", code[seq_len(n)]),
      paste(".default =", code[n + 1L])
    )
    out <- r_call("case_when", args)
  } else {
    tests <- vapply(conditions, function(x) {
      # fcase() needs a value for each row.
      if (x$scalar) paste0("rep(", x$code, ", .N)") else x$code
    }, "")
    pairs <- paste0(tests, ", ", code[seq_len(n)])
    out <- r_call("fcase", c(pairs, paste("default =", code[n + 1L])))
  }
  known <- values[vapply(values, `[[`, "", "type") != "null"]
  piece(
    out, type, nullable = nullable,
    whole = all(vapply(known, `[[`, logical(1), "whole")),
    size = max(0, vapply(known, `[[`, numeric(1), "size"))
  )
}

translate_if <- function(args, ctx) {
  n <- (length(args) - 1L) / 2L
  conditions <- lapply(args[2L * seq_len(n) - 1L], translate_condition, ctx = ctx)
  values <- lapply(args[c(2L * seq_len(n), length(args))], translate, ctx = ctx)
  choose(conditions, values, ctx)
}

translate_call <- function(ast, ctx, truthy) {
  known <- function_table()
  at <- match(tolower(ast$value), tolower(names(known)))
  if (is.na(at)) {
    return(todo_piece(paste0("function ", ast$value, "()"), ctx))
  }
  entry <- known[[at]]
  n <- length(ast$args)
  if (n < entry$min || n > entry$max) {
    ctx$todo(
      names(known)[at], "() was given ", n, " argument", if (n != 1L) "s",
      ", which is not a form that this package knows."
    )
    return(piece(paste0("ax_todo(", r_string(paste0("function ", names(known)[at], "()")), ")"), scalar = TRUE))
  }
  if (!is.null(entry$note)) {
    ctx$note(names(known)[at], "(): ", entry$note)
  }
  if (!is.null(entry$special)) {
    return(entry$special(ast$args, ctx))
  }
  args <- lapply(ast$args, translate, ctx = ctx)
  entry$build(args, ctx)
}
