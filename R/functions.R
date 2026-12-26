# The Alteryx functions that can be converted. Each entry has the number of
# arguments that is accepted and a `build` function that writes the R code.

fn <- function(category, min, max, r, build = NULL, special = NULL, note = NULL) {
  list(
    category = category, min = min, max = max, r = r, build = build,
    special = special, note = note
  )
}

# Common builders -----------------------------------------------------------

# A numeric function that has the same meaning in R.
same_math <- function(name) {
  function(args, ctx) {
    args <- lapply(args, check_number, ctx = ctx)
    call_piece(name, args, "num")
  }
}

# A helper that takes its arguments in the same order as Alteryx.
helper <- function(name, type, nullable = NULL) {
  function(args, ctx) {
    null <- if (is.null(nullable)) any_nullable(args) else nullable
    call_piece(name, lapply(args, null_as_na), type, nullable = null)
  }
}

null_as_na <- function(x) {
  if (x$type == "null") as_text(x) else x
}

flag_code <- function(x) {
  if (is.null(x$literal)) {
    if (x$type == "bool") x$code else paste(wrap(x, 51), "!= 0")
  } else {
    as.character(x$literal != 0)
  }
}

# Contains(), StartsWith() and the REGEX functions ignore case by default.
with_case_flag <- function(name, type, position) {
  function(args, ctx) {
    main <- lapply(args[seq_len(position - 1L)], null_as_na)
    if (length(args) >= position && flag_code(args[[position]]) != "TRUE") {
      main <- c(main, list(ignore_case = flag_code(args[[position]])))
      names(main)[seq_len(position - 1L)] <- ""
    }
    call_piece(name, main, type, from = args, nullable = type == "str" && any_nullable(args))
  }
}

is_whole <- function(x, least = 0) {
  !is.null(x$literal) && is.numeric(x$literal) && x$literal == trunc(x$literal) &&
    x$literal >= least
}

replace_builder <- function(base, first) {
  function(args, ctx) {
    fixed <- vapply(args[2:3], function(a) !is.null(a$literal), logical(1))
    if (all(fixed) && args[[2L]]$literal != "") {
      call_piece(
        base, list(args[[2L]], args[[3L]], as_text(args[[1L]]), fixed = "TRUE"),
        "str", from = args
      )
    } else {
      extra <- if (first) list(first = "TRUE")
      call_piece("ax_replace", c(lapply(args, null_as_na), extra), "str", from = args)
    }
  }
}

trim_builder <- function(side) {
  function(args, ctx) {
    which <- if (side != "both") list(r_string(side))
    if (length(args) == 1L) {
      args[[1L]] <- as_text(args[[1L]])
      call_piece("trimws", c(args, which), "str", from = args)
    } else {
      call_piece("ax_trim", c(args, which), "str", from = args)
    }
  }
}

pad_builder <- function(side) {
  function(args, ctx) {
    call_piece("ax_pad", c(args, list(r_string(side))), "str", from = args)
  }
}

date_part <- function(part) {
  function(args, ctx) {
    call_piece("ax_date_part", c(args, list(r_string(part))), "num", from = args, nullable = TRUE)
  }
}

row_extreme <- function(name) {
  function(args, ctx) {
    args <- unify(args, ctx, "Min or Max")
    types <- unique(vapply(args, `[[`, "", "type"))
    type <- if (all(types %in% c("num", "int"))) "num" else if (length(types) == 1L) types else "unknown"
    call_piece(
      name, c(args, list(na.rm = "TRUE")), type, from = args,
      nullable = all(vapply(args, `[[`, logical(1), "nullable"))
    )
  }
}

known_date_codes <- c(
  "Y", "m", "d", "y", "b", "B", "h", "a", "A", "j", "H", "I", "M", "S", "p",
  "T", "D", "u", "w", "U", "W", "C", "e", "%"
)

# Reports date format codes that R reads differently or does not know.
check_date_format <- function(x, name, ctx, not_for_reading = character()) {
  if (is.null(x$literal)) {
    return(invisible())
  }
  used <- regmatches(x$literal, gregexpr("%([0-9]+|.)", x$literal))[[1L]]
  odd <- setdiff(used, paste0("%", setdiff(known_date_codes, not_for_reading)))
  if (length(odd) > 0L) {
    ctx$todo(name, "() uses the format code ", paste(odd, collapse = ", "), ", which is not supported.")
  }
}

check_date_unit <- function(x, name, allowed, ctx) {
  unit <- if (is.null(x$literal)) NULL else sub("s$", "", tolower(x$literal))
  if (!is.null(unit) && !unit %in% allowed) {
    ctx$todo(name, "() uses the unit \"", x$literal, "\", which is not supported.")
  }
}

date_units <- c("year", "month", "day", "hour", "minute", "min", "second", "sec")

random_code <- function(ctx) {
  if (ctx$style == "tidyverse") "runif(n())" else "runif(.N)"
}
random_note <- "random numbers will differ from those in Alteryx."

# The table -----------------------------------------------------------------

function_cache <- new.env(parent = emptyenv())

function_table <- function() {
  if (is.null(function_cache$table)) function_cache$table <- build_function_table()
  function_cache$table
}

build_function_table <- function() {
  many <- 100L
  list(
    # Conditions
    IIF = fn("Conditional", 3, 3, "`case_when()` or `fcase()`", special = function(args, ctx) {
      translate_if(args, ctx)
    }),
    Switch = fn("Conditional", 2, many, "`case_when()` or `fcase()`", special = function(args, ctx) {
      parts <- lapply(args, translate, ctx = ctx)
      cases <- parts[-(1:2)]
      if (length(cases) %% 2L != 0L) {
        return(todo_piece("function Switch() with a case that has no result", ctx))
      }
      if (length(cases) == 0L) {
        return(parts[[2L]])
      }
      odd <- seq(1L, length(cases), by = 2L)
      tests <- lapply(cases[odd], function(case) compare("==", parts[[1L]], case, ctx, TRUE))
      choose(tests, c(cases[odd + 1L], parts[2L]), ctx)
    }),

    # Nulls and tests
    Null = fn("Test", 0, 0, "`NA`", function(args, ctx) piece("NA", "null", scalar = TRUE)),
    IsNull = fn("Test", 1, 1, "`is.na()`", function(args, ctx) {
      call_piece("is.na", args, "bool", nullable = FALSE)
    }),
    IsEmpty = fn("Test", 1, 1, "`is.na(x) | x == \"\"`", function(args, ctx) {
      x <- args[[1L]]
      if (!x$type %in% c("str", "unknown")) {
        return(call_piece("is.na", args, "bool", nullable = FALSE))
      }
      text <- if (x$type == "unknown") paste0("as.character(", x$code, ")") else wrap(x, 51)
      piece(
        paste0("is.na(", x$code, ") | ", text, " == \"\""), "bool",
        prec[["or"]], FALSE, x$scalar
      )
    }),
    IsInteger = fn("Test", 1, 1, "helper", helper("ax_is_integer", "bool", FALSE)),
    IsNumber = fn("Test", 1, 1, "checks the column type", type_test(c("num", "int"), "is.numeric")),
    IsString = fn("Test", 1, 1, "checks the column type", type_test("str", "is.character")),
    EqualStrings = fn("Test", 2, 2, "helper", function(args, ctx) {
      compare("==", as_text(args[[1L]]), as_text(args[[2L]]), ctx, FALSE)
    }),
    CompareEpsilon = fn("Test", 3, 3, "`abs(x - y) <= e`", function(args, ctx) {
      code <- paste0("abs(", args[[1L]]$code, " - ", wrap(args[[2L]], 61), ") <= ", wrap(args[[3L]], 51))
      no_null(piece(code, "bool", prec[["compare"]], any_nullable(args), all_scalar(args)), ctx)
    }),
    Coalesce = fn("Test", 1, many, "`coalesce()` or `fcoalesce()`", function(args, ctx) {
      args <- lapply(unify(args, ctx, "Coalesce"), as_double_if_int)
      types <- setdiff(vapply(args, `[[`, "", "type"), "null")
      args <- args[vapply(args, `[[`, "", "type") != "null"]
      if (length(args) == 0L) {
        return(piece("NA", "null", scalar = TRUE))
      }
      call_piece(
        if (ctx$style == "tidyverse") "coalesce" else "fcoalesce", args, types[1L],
        nullable = all(vapply(args, `[[`, logical(1), "nullable"))
      )
    }),

    # Text
    Contains = fn("String", 2, 3, "helper", with_case_flag("ax_contains", "bool", 3L)),
    StartsWith = fn("String", 2, 3, "helper", with_case_flag("ax_starts_with", "bool", 3L)),
    EndsWith = fn("String", 2, 3, "helper", with_case_flag("ax_ends_with", "bool", 3L)),
    FindString = fn("String", 2, 2, "helper", helper("ax_find_string", "num", FALSE)),
    Left = fn("String", 2, 2, "`substr()`", function(args, ctx) {
      if (is_whole(args[[2L]])) {
        call_piece("substr", list(as_text(args[[1L]]), "1", args[[2L]]), "str", from = args)
      } else {
        call_piece("ax_left", args, "str")
      }
    }),
    Right = fn("String", 2, 2, "helper", helper("ax_right", "str")),
    Substring = fn("String", 2, 3, "`substr()`, with the start counted from 1", function(args, ctx) {
      if (!all(vapply(args[-1L], is_whole, logical(1)))) {
        return(call_piece("ax_substring", args, "str"))
      }
      start <- args[[2L]]$literal
      x <- as_text(args[[1L]])
      if (length(args) == 2L) {
        call_piece("substring", list(x, r_number(start + 1)), "str", from = args)
      } else {
        end <- start + args[[3L]]$literal
        call_piece("substr", list(x, r_number(start + 1), r_number(end)), "str", from = args)
      }
    }),
    Length = fn("String", 1, 1, "helper", helper("ax_length", "num", FALSE)),
    Uppercase = fn("String", 1, 1, "`toupper()`", text_function("toupper")),
    LowerCase = fn("String", 1, 1, "`tolower()`", text_function("tolower")),
    TitleCase = fn("String", 1, 1, "helper", helper("ax_title_case", "str")),
    Trim = fn("String", 1, 2, "`trimws()` or helper", trim_builder("both")),
    TrimLeft = fn("String", 1, 2, "`trimws()` or helper", trim_builder("left")),
    TrimRight = fn("String", 1, 2, "`trimws()` or helper", trim_builder("right")),
    PadLeft = fn("String", 3, 3, "helper", pad_builder("left")),
    PadRight = fn("String", 3, 3, "helper", pad_builder("right")),
    Replace = fn("String", 3, 3, "`gsub(fixed = TRUE)`", replace_builder("gsub", FALSE)),
    ReplaceFirst = fn("String", 3, 3, "`sub(fixed = TRUE)`", replace_builder("sub", TRUE)),
    ReplaceChar = fn("String", 3, 3, "helper", function(args, ctx) {
      if (is.null(args[[2L]]$literal) || is.null(args[[3L]]$literal)) {
        return(todo_piece("function ReplaceChar() with a field as its second or third argument", ctx))
      }
      call_piece("ax_replace_char", args, "str")
    }),
    ReverseString = fn("String", 1, 1, "helper", helper("ax_reverse", "str")),
    GetWord = fn("String", 2, 2, "helper", helper("ax_get_word", "str", TRUE)),
    CountWords = fn("String", 1, 1, "helper", helper("ax_count_words", "num", FALSE)),
    StripQuotes = fn("String", 1, 1, "helper", helper("ax_strip_quotes", "str")),
    REGEX_Match = fn("String", 2, 3, "`grepl(perl = TRUE)`", fixed_pattern(with_case_flag("ax_regex_match", "bool", 3L))),
    REGEX_Replace = fn("String", 3, 4, "`gsub(perl = TRUE)`", fixed_pattern(with_case_flag("ax_regex_replace", "str", 4L), 2:3)),
    REGEX_CountMatches = fn("String", 2, 3, "`gregexpr(perl = TRUE)`", fixed_pattern(with_case_flag("ax_regex_count", "num", 3L))),

    # Numbers
    Abs = fn("Math", 1, 1, "`abs()`", same_math("abs")),
    Ceil = fn("Math", 1, 2, "`ceiling()` or helper", multiple_builder("ceiling", "ax_ceiling")),
    Floor = fn("Math", 1, 2, "`floor()` or helper", multiple_builder("floor", "ax_floor")),
    Round = fn("Math", 1, 2, "helper, because R rounds halves to even", helper("ax_round", "num")),
    Mod = fn("Math", 2, 2, "helper", helper("ax_mod", "num", TRUE)),
    Pow = fn("Math", 2, 2, "`^`", function(args, ctx) {
      args <- lapply(args, check_number, ctx = ctx)
      piece(
        paste0(wrap(args[[1L]], 100), "^", wrap(args[[2L]], 100)), "num", 95,
        any_nullable(args), all_scalar(args)
      )
    }),
    Sqrt = fn("Math", 1, 1, "`sqrt()`", same_math("sqrt")),
    Exp = fn("Math", 1, 1, "`exp()`", same_math("exp")),
    Log = fn("Math", 1, 1, "`log()`", same_math("log")),
    Log10 = fn("Math", 1, 1, "`log10()`", same_math("log10")),
    PI = fn("Math", 0, 0, "`pi`", function(args, ctx) {
      code <- if ("pi" %in% ctx$schema$fields$name) "base::pi" else "pi"
      piece(code, "num", nullable = FALSE, scalar = TRUE)
    }),
    Sin = fn("Math", 1, 1, "`sin()`", same_math("sin")),
    Cos = fn("Math", 1, 1, "`cos()`", same_math("cos")),
    Tan = fn("Math", 1, 1, "`tan()`", same_math("tan")),
    ASin = fn("Math", 1, 1, "`asin()`", same_math("asin")),
    ACos = fn("Math", 1, 1, "`acos()`", same_math("acos")),
    ATan = fn("Math", 1, 1, "`atan()`", same_math("atan")),
    ATan2 = fn("Math", 2, 2, "`atan2()`", same_math("atan2")),
    Factorial = fn("Math", 1, 1, "`factorial()`", same_math("factorial")),
    Average = fn("Math", 1, many, "helper, because Alteryx counts Null as 0", helper("ax_row_average", "num", FALSE)),
    AverageNonNull = fn("Math", 1, many, "helper", by_row("mean")),
    Median = fn("Math", 1, many, "helper", by_row("median")),
    Min = fn("Math", 1, many, "`pmin(na.rm = TRUE)`", row_extreme("pmin")),
    Max = fn("Math", 1, many, "`pmax(na.rm = TRUE)`", row_extreme("pmax")),
    Between = fn("Math", 3, 3, "`>=` and `<=`", function(args, ctx) {
      low <- compare(">=", args[[1L]], args[[2L]], ctx, FALSE)
      high <- compare("<=", args[[1L]], args[[3L]], ctx, FALSE)
      piece(paste(wrap(low, 31), "&", wrap(high, 31)), "bool", prec[["and"]], FALSE, all_scalar(args))
    }),
    Bound = fn("Math", 3, 3, "`pmin()` and `pmax()`", function(args, ctx) {
      code <- paste0("pmin(pmax(", args[[1L]]$code, ", ", args[[2L]]$code, "), ", args[[3L]]$code, ")")
      piece(code, "num", nullable = any_nullable(args), scalar = all_scalar(args))
    }),
    Rand = fn("Math", 0, 0, "`runif()`", function(args, ctx) {
      piece(random_code(ctx), "num", nullable = FALSE)
    }, note = random_note),
    RandInt = fn("Math", 1, 1, "`runif()`", function(args, ctx) {
      piece(
        paste0("floor(", random_code(ctx), " * (", args[[1L]]$code, " + 1))"), "num",
        nullable = args[[1L]]$nullable
      )
    }, note = random_note),

    # Conversion
    ToNumber = fn("Conversion", 1, 3, "helper", function(args, ctx) {
      keep <- if (length(args) == 3L && flag_code(args[[3L]]) != "FALSE") {
        list(keep_nulls = flag_code(args[[3L]]))
      }
      out <- call_piece(
        "ax_to_number", c(list(null_as_na(args[[1L]])), keep), "num",
        from = args[1L], nullable = !is.null(keep)
      )
      out
    }),
    ToString = fn("Conversion", 1, 3, "helper", function(args, ctx) {
      extra <- list()
      if (length(args) >= 2L) extra$decimals <- args[[2L]]$code
      if (length(args) == 3L) {
        mark <- args[[3L]]$literal
        if (is.null(mark)) {
          return(todo_piece("function ToString() with a field as its third argument", ctx))
        }
        if (!identical(mark, 0)) extra$thousands <- r_string(if (is.numeric(mark)) "," else mark)
      }
      call_piece("ax_to_string", c(args[1L], extra), "str", from = args[1L])
    }),
    CharToInt = fn("Conversion", 1, 1, "`utf8ToInt()`", helper("ax_char_to_int", "num", TRUE)),
    CharFromInt = fn("Conversion", 1, 1, "`intToUtf8()`", helper("ax_char_from_int", "str", TRUE)),
    ToDegrees = fn("Conversion", 1, 1, "`x * 180 / pi`", function(args, ctx) {
      piece(paste(wrap(args[[1L]], 70), "* 180 / pi"), "num", prec[["product"]], args[[1L]]$nullable, args[[1L]]$scalar)
    }),
    ToRadians = fn("Conversion", 1, 1, "`x * pi / 180`", function(args, ctx) {
      piece(paste(wrap(args[[1L]], 70), "* pi / 180"), "num", prec[["product"]], args[[1L]]$nullable, args[[1L]]$scalar)
    }),
    ToDate = fn("Conversion", 1, 1, "helper", helper("ax_to_date", "date", TRUE)),
    ToDateTime = fn("Conversion", 1, 1, "helper", helper("ax_to_datetime", "datetime", TRUE)),

    # Dates
    DateTimeToday = fn("DateTime", 0, 0, "`Sys.Date()`", function(args, ctx) {
      piece("Sys.Date()", "date", nullable = FALSE, scalar = TRUE)
    }),
    DateTimeNow = fn("DateTime", 0, 0, "helper", function(args, ctx) {
      piece("ax_now()", "datetime", nullable = FALSE, scalar = TRUE)
    }),
    DateTimeFirstOfMonth = fn("DateTime", 0, 0, "helper", function(args, ctx) {
      piece("ax_date_trim(ax_now(), \"month\")", "datetime", nullable = FALSE, scalar = TRUE)
    }),
    DateTimeLastOfMonth = fn("DateTime", 0, 0, "helper", function(args, ctx) {
      piece("ax_date_trim(ax_now(), \"lastofmonth\")", "datetime", nullable = FALSE, scalar = TRUE)
    }),
    DateTimeYear = fn("DateTime", 1, 1, "helper", date_part("year")),
    DateTimeQuarter = fn("DateTime", 1, 1, "helper", date_part("quarter")),
    DateTimeMonth = fn("DateTime", 1, 1, "helper", date_part("month")),
    DateTimeDay = fn("DateTime", 1, 1, "helper", date_part("day")),
    DateTimeHour = fn("DateTime", 1, 1, "helper", date_part("hour")),
    DateTimeMinutes = fn("DateTime", 1, 1, "helper", date_part("minute")),
    DateTimeSeconds = fn("DateTime", 1, 1, "helper", date_part("second")),
    DateTimeAdd = fn("DateTime", 3, 3, "helper", function(args, ctx) {
      check_date_unit(args[[3L]], "DateTimeAdd", date_units, ctx)
      call_piece("ax_date_add", args, "datetime", nullable = TRUE)
    }),
    DateTimeDiff = fn("DateTime", 3, 3, "helper", function(args, ctx) {
      check_date_unit(args[[3L]], "DateTimeDiff", date_units, ctx)
      call_piece("ax_date_diff", args, "num", nullable = TRUE)
    }),
    DateTimeTrim = fn("DateTime", 2, 2, "helper", function(args, ctx) {
      check_date_unit(args[[2L]], "DateTimeTrim", c(
        "year", "month", "firstofmonth", "lastofmonth", "day", "hour", "minute", "second"
      ), ctx)
      call_piece("ax_date_trim", args, "datetime", nullable = TRUE)
    }),
    DateTimeFormat = fn("DateTime", 1, 2, "`format()`", function(args, ctx) {
      if (length(args) == 2L) check_date_format(args[[2L]], "DateTimeFormat", ctx)
      call_piece("ax_date_format", args, "str", nullable = TRUE)
    }),
    DateTimeParse = fn("DateTime", 2, 2, "`strptime()`", function(args, ctx) {
      check_date_format(args[[2L]], "DateTimeParse", ctx, c("U", "W", "u", "w", "C", "D"))
      args[[1L]] <- as_text(args[[1L]])
      call_piece("ax_date_parse", args, "datetime", nullable = TRUE)
    })
  )
}

as_double_if_int <- function(x) if (x$type == "int") as_double(x) else x

type_test <- function(types, check) {
  function(args, ctx) {
    x <- args[[1L]]
    if (x$type != "unknown") {
      return(piece(as.character(x$type %in% types), "bool", nullable = FALSE, scalar = TRUE))
    }
    piece(paste0(check, "(", x$code, ")"), "bool", nullable = FALSE, scalar = TRUE)
  }
}

text_function <- function(name) {
  function(args, ctx) call_piece(name, list(as_text(args[[1L]])), "str")
}

multiple_builder <- function(base, helper_name) {
  function(args, ctx) {
    args <- lapply(args, check_number, ctx = ctx)
    call_piece(if (length(args) == 1L) base else helper_name, args, "num")
  }
}

by_row <- function(name) {
  function(args, ctx) {
    call_piece("ax_by_row", c(list(name), args), "num", from = args, nullable = TRUE)
  }
}

# R matches one pattern at a time, so the pattern cannot come from a field.
fixed_pattern <- function(build, at = 2L) {
  function(args, ctx) {
    if (any(vapply(args[at], function(a) is.null(a$literal), logical(1)))) {
      return(todo_piece("REGEX function with a pattern or replacement that is not a fixed text", ctx))
    }
    build(args, ctx)
  }
}
