test_that("comparisons treat nulls as Alteryx does", {
  data <- cells(a = c("1", "2", NA, NA), b = c("1", NA, "2", NA))
  check <- function(expression) evaluate(expression, data, "Bool")
  expect_equal(check("[a] = [b]"), c(TRUE, FALSE, FALSE, TRUE))
  expect_equal(check("[a] != [b]"), c(FALSE, TRUE, TRUE, FALSE))
  expect_equal(check("[a] < [b]"), c(FALSE, FALSE, FALSE, FALSE))
  expect_equal(check("[a] <= [b]"), c(TRUE, FALSE, FALSE, TRUE))
  expect_equal(check("[a] >= [b]"), c(TRUE, FALSE, FALSE, TRUE))
  expect_equal(check("[a] = 1"), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(check("1 = [a]"), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(check("[a] != 1"), c(FALSE, TRUE, TRUE, TRUE))
  expect_equal(check("[a] > 1"), c(FALSE, TRUE, FALSE, FALSE))
  expect_equal(check("!([a] > 1)"), c(TRUE, FALSE, TRUE, TRUE))
  expect_equal(check("[a] = Null()"), c(FALSE, FALSE, TRUE, TRUE))
  expect_equal(check("[a] > Null()"), rep(FALSE, 4))
  expect_equal(check("1 != 2"), rep(TRUE, 4))
  expect_equal(check("Length(ToString([a])) = 1"), c(TRUE, TRUE, FALSE, FALSE))
})

test_that("text comparisons are case-sensitive and use character codes", {
  data <- cells(a = c("b", "B", "x", NA), b = c("a", "a", "x", NA))
  check <- function(expression) evaluate(expression, data, "Bool")
  expect_equal(check("[a] = 'b'"), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(check("[a] > [b]"), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(check("[a] <= [b]"), c(FALSE, TRUE, TRUE, TRUE))
  expect_equal(check("[a] < 'c'"), c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(check("EqualStrings([a], [b])"), c(FALSE, FALSE, TRUE, TRUE))
})

test_that("AND, OR, NOT and IN work together", {
  data <- cells(a = c("1", "5", NA), t = c("x", "y", NA))
  check <- function(expression) evaluate(expression, data, "Bool")
  expect_equal(check("[a] > 0 AND [t] = 'x' OR IsNull([a])"), c(TRUE, FALSE, TRUE))
  expect_equal(check("([a] > 0 OR [t] = 'x') AND [a] < 3"), c(TRUE, FALSE, FALSE))
  expect_equal(check("[a] IN (1, 2)"), c(TRUE, FALSE, FALSE))
  expect_equal(check("[a] NOT IN (1, 2)"), c(FALSE, TRUE, TRUE))
  expect_equal(check("[t] IN ('x', 'z')"), c(TRUE, FALSE, FALSE))
  expect_equal(check("5 IN ([a], 7)"), c(FALSE, TRUE, FALSE))
  expect_equal(check("[a] IN ()"), rep(FALSE, 3))
  expect_equal(check("NOT [a]"), c(FALSE, FALSE, NA))
})

test_that("IF, IIF and Switch pick a value and treat null conditions as false", {
  data <- cells(a = c("1", "20", NA))
  expect_equal(
    evaluate("IF [a] > 10 THEN 'high' ELSEIF [a] > 0 THEN 'low' ELSE 'none' ENDIF", data, "V_String"),
    c("low", "high", "none")
  )
  expect_equal(evaluate("IIF([a] > 10, [a], 0)", data), c(0, 20, 0))
  expect_equal(evaluate("IIF([a] > 10, Null(), [a])", data), c(1, NA, NA))
  expect_equal(evaluate("IIF([a] > 10, Null(), 'x')", data, "V_String"), c("x", NA, "x"))
  expect_equal(evaluate("IIF(1 = 1, [a], 0)", data), c(1, 20, NA))
  expect_equal(evaluate("IF 1 = 2 THEN 'a' ELSE 'b' ENDIF", data, "V_String"), rep("b", 3))
  expect_equal(evaluate("IF [a] THEN 1 ELSE 0 ENDIF", data), c(1, 1, 0))
  expect_equal(evaluate("IF Null() THEN 1 ELSE 0 ENDIF", data), c(0, 0, 0))
  expect_equal(
    evaluate("IF [a] > 10 THEN 1 ELSEIF 1 = 1 THEN 2 ELSE 3 ENDIF", data), c(2, 1, 2)
  )
  expect_equal(evaluate("Switch([a], 'other', 1, 'one', 20, 'twenty')", data, "V_String"), c("one", "twenty", "other"))
  expect_equal(evaluate("Switch([a], 5)", data), c(5, 5, 5))
})

test_that("arithmetic handles nulls and division by zero", {
  data <- cells(a = c("7", "-7", NA), b = c("2", "0", "1"))
  expect_equal(evaluate("[a] + [b] * 2 - 1", data), c(10, -8, NA))
  expect_equal(evaluate("[a] / [b]", data), c(3.5, NA, NA))
  expect_equal(evaluate("[a] / 2", data), c(3.5, -3.5, NA))
  expect_equal(evaluate("-([a] - [b]) - (1 - 2)", data), c(-4, 8, NA))
  expect_equal(evaluate("[a] + Null()", data), c(NA_real_, NA, NA))
  expect_equal(evaluate("0 / 0"), NA_real_)
})

test_that("+ joins text and skips nulls", {
  data <- cells(a = c("x", NA), b = c("y", NA))
  expect_equal(evaluate("[a] + [b]", data, "V_String"), c("xy", NA))
  expect_equal(evaluate("[a] + '-' + [b]", data, "V_String"), c("x-y", "-"))
  expect_equal(evaluate("[a] + Null()", data, "V_String"), c("x", NA))
  expect_equal(evaluate("'a' + 'b'", type = "V_String"), "ab")
})

test_that("numeric functions give Alteryx results", {
  expect_equal(evaluate("Round(1.25, 0.1)"), 1.3)
  expect_equal(evaluate("Round(-1.5, 1)"), -1)
  expect_equal(evaluate("Round(2.5)"), 3)
  expect_equal(evaluate("Round(15, 10)"), 20)
  expect_equal(evaluate("Mod(-6, 4)"), -2)
  expect_equal(evaluate("Mod(6, -4)"), 2)
  expect_equal(evaluate("Mod(6, 0.4)"), NA_real_)
  expect_equal(evaluate("Ceil(9.567)"), 10)
  expect_equal(evaluate("Ceil(9.567, 0.5)"), 10)
  expect_equal(evaluate("Floor(4.567)"), 4)
  expect_equal(evaluate("Floor(4.567, 0.5)"), 4.5)
  expect_equal(evaluate("Abs(-32) + Sqrt(100) + Pow(2, 3)"), 50)
  expect_equal(evaluate("Pow(-2, 2)"), 4)
  expect_equal(evaluate("Exp(0) + Log10(100) + Log(1)"), 3)
  expect_equal(evaluate("Factorial(5)"), 120)
  expect_equal(evaluate("Sin(0) + Cos(0) + Tan(0) + ASin(0) + ACos(1) + ATan(0)"), 1)
  expect_equal(evaluate("ATan2(4, -3)"), 2.2143, tolerance = 1e-4)
  expect_equal(evaluate("ToDegrees(PI())"), 180)
  expect_equal(evaluate("ToRadians(180)"), pi)
  expect_equal(evaluate("Bound(15, 1, 10)"), 10)
})

test_that("functions across fields treat nulls as documented", {
  data <- cells(a = c("20", NA), b = c("30", NA), c = c("55", "6"))
  expect_equal(evaluate("Average([a], [b], [c])", data), c(35, 2))
  expect_equal(evaluate("AverageNonNull([a], [b], [c])", data), c(35, 6))
  expect_equal(evaluate("Median([a], [b], [c])", data), c(30, 6))
  expect_equal(evaluate("Min([a], [b], [c])", data), c(20, 6))
  expect_equal(evaluate("Max([a], [b])", data), c(30, NA))
  expect_equal(evaluate("Coalesce([a], [b], 0)", data), c(20, 0))
  expect_equal(evaluate("Coalesce(Null())", data), c(NA_real_, NA))
  expect_equal(evaluate("Between([a], 20, 25)", data, "Bool"), c(TRUE, FALSE))
  expect_equal(evaluate("CompareEpsilon([a], [b], 10)", data, "Bool"), c(TRUE, FALSE))
})

test_that("random functions stay in range", {
  data <- cells(a = as.character(1:50))
  for (style in c("tidyverse", "data.table")) {
    skip_if_no_styles()
    path <- workflow_file(list(
      text_input(1, data), node(2, "formula", formula_config(c("r", "i"), c("Rand()", "RandInt(3)")))
    ), "1 > 2")
    script <- yxmd_to_r(path, style)
    expect_match(script, "NOTE: Rand\\(\\)", all = FALSE)
    out <- run_script(script)$formula_2
    expect_true(all(out$r >= 0 & out$r < 1))
    expect_true(all(out$i %in% 0:3))
    expect_gt(length(unique(out$r)), 40)
  }
})

test_that("tests of values work", {
  data <- cells(t = c("a", NA, "12"), n = c("1", "1.5", NA))
  check <- function(expression) evaluate(expression, data, "Bool")
  expect_equal(check("IsNull([t])"), c(FALSE, TRUE, FALSE))
  expect_equal(check("IsEmpty([t])"), c(FALSE, TRUE, FALSE))
  expect_equal(check("IsEmpty([n])"), c(FALSE, FALSE, TRUE))
  expect_equal(check("IsInteger([t])"), c(FALSE, FALSE, TRUE))
  expect_equal(check("IsInteger([n])"), c(TRUE, FALSE, FALSE))
  expect_equal(check("IsNumber([n])"), rep(TRUE, 3))
  expect_equal(check("IsString([n])"), rep(FALSE, 3))
  expect_equal(evaluate("IsEmpty('')", type = "Bool"), TRUE)
})

test_that("text functions count positions from 0", {
  data <- cells(a = c("Hello World", NA, "abc"))
  text <- function(expression) evaluate(expression, data, "V_String")
  expect_equal(text("Left([a], 3)"), c("Hel", NA, "abc"))
  expect_equal(text("Left([a], -1)"), c("Hello World", NA, "abc"))
  expect_equal(text("Left('abcdef', Length([a]))"), c("abcdef", "", "abc"))
  expect_equal(text("Right([a], 2)"), c("ld", NA, "bc"))
  expect_equal(text("Right([a], 50)"), c("Hello World", NA, "abc"))
  expect_equal(text("Substring([a], 1, 2)"), c("el", NA, "bc"))
  expect_equal(text("Substring([a], 1)"), c("ello World", NA, "bc"))
  expect_equal(text("Substring([a], Length([a]) - 1, 1)"), c("d", NA, "c"))
  expect_equal(evaluate("FindString([a], 'World')", data), c(6, -1, -1))
  expect_equal(evaluate("FindString([a], [a])", data), c(0, -1, 0))
  expect_equal(evaluate("Length([a])", data), c(11, 0, 3))
  expect_equal(text("GetWord([a], 1)"), c("World", NA, NA))
  expect_equal(evaluate("CountWords([a])", data), c(2, 0, 1))
})

test_that("text functions change text", {
  data <- cells(a = c("o'neil smith-jones", NA))
  text <- function(expression) evaluate(expression, data, "V_String")
  expect_equal(text("Uppercase([a])"), c("O'NEIL SMITH-JONES", NA))
  expect_equal(text("LowerCase('ABC')"), c("abc", "abc"))
  expect_equal(text("TitleCase([a])"), c("O'neil Smith-Jones", NA))
  expect_equal(text("Replace([a], 'n', '*')"), c("o'*eil smith-jo*es", NA))
  expect_equal(text("ReplaceFirst([a], 's', 'S')"), c("o'neil Smith-jones", NA))
  expect_equal(text("Replace([a], [a], '.')"), c(".", NA))
  expect_equal(text("ReplaceFirst([a], Left([a], 1), Null())"), c("'neil smith-jones", NA))
  expect_equal(text("ReplaceChar([a], \"'-\", '_x')"), c("o_neil smith_jones", NA))
  expect_equal(text("ReplaceChar([a], \"'-\", '')"), c("oneil smithjones", NA))
  expect_equal(text("ReverseString(Left([a], 3))"), c("n'o", NA))
  expect_equal(text("PadLeft('7', 3, '0x')"), c("007", "007"))
  expect_equal(text("PadRight([a], 20, '.')"), c("o'neil smith-jones..", NA))
  expect_equal(text("Trim('  x  ') + '|'"), c("x|", "x|"))
  expect_equal(text("TrimLeft('  x ') + '|'"), c("x |", "x |"))
  expect_equal(text("TrimRight('x]-^\\', '-\\^]')"), c("x", "x"))
  expect_equal(text("Trim('--x--', '-')"), c("x", "x"))
  expect_equal(text("TrimLeft('00120', '0')"), c("120", "120"))
  expect_equal(text("StripQuotes('\"q\"')"), c("q", "q"))
})

test_that("searches ignore case unless told otherwise", {
  data <- cells(a = c("Alpha.Beta", NA, "gamma"), b = c("BETA", "x", "mm"))
  check <- function(expression) evaluate(expression, data, "Bool")
  expect_equal(check("Contains([a], 'BETA')"), c(TRUE, FALSE, FALSE))
  expect_equal(check("Contains([a], 'BETA', 0)"), c(FALSE, FALSE, FALSE))
  expect_equal(check("Contains([a], [b])"), c(TRUE, FALSE, TRUE))
  expect_equal(check("StartsWith([a], 'alpha')"), c(TRUE, FALSE, FALSE))
  expect_equal(check("StartsWith([a], 'alpha', 0)"), c(FALSE, FALSE, FALSE))
  expect_equal(check("EndsWith([a], 'BETA', 1)"), c(TRUE, FALSE, FALSE))
  expect_equal(check("EndsWith([a], 'A', 0)"), c(FALSE, FALSE, FALSE))
  expect_equal(check("REGEX_Match([a], '[a-z]+')"), c(FALSE, FALSE, TRUE))
  expect_equal(check("REGEX_Match([a], 'ALPHA.*')"), c(TRUE, FALSE, FALSE))
  expect_equal(check("REGEX_Match([a], 'ALPHA.*', 0)"), c(FALSE, FALSE, FALSE))
  expect_equal(
    evaluate("REGEX_Replace([a], '(\\w+)\\.(\\w+)', '$2\\$1')", data, "V_String"),
    c("Beta\\Alpha", NA, "gamma")
  )
  expect_equal(evaluate("REGEX_CountMatches([a], 'a')", data), c(3, 0, 2))
})

test_that("conversions follow Alteryx rules", {
  expect_equal(evaluate("ToNumber('2022 June')"), 2022)
  expect_equal(evaluate("ToNumber('June 2022')"), 0)
  expect_equal(evaluate("ToNumber('June 2022', 1, 1)"), NA_real_)
  expect_equal(evaluate("ToNumber('1,234.5')"), 1234.5)
  expect_equal(evaluate("ToNumber(Null())"), 0)
  expect_equal(evaluate("ToNumber('-.5')"), -0.5)
  text <- function(expression) evaluate(expression, type = "V_String")
  expect_equal(text("ToString(10.4, 2)"), "10.40")
  expect_equal(text("ToString(1000.4, 2, 1)"), "1,000.40")
  expect_equal(text("ToString(1000.4, 1, 0)"), "1000.4")
  expect_equal(text("ToString(1234567.89, 2, ' ')"), "1 234 567.89")
  expect_equal(text("ToString(100000)"), "100000")
  expect_equal(text("ToString(0.1)"), "0.1")
  expect_equal(text("ToString(1 = 1)"), "True")
  expect_equal(text("ToString(12345678901234567000)"), format(12345678901234567000, scientific = FALSE, digits = 15))
  expect_equal(evaluate("CharToInt('B')"), 66)
  expect_equal(evaluate("CharToInt('')"), NA_real_)
  expect_equal(text("CharFromInt(169)"), "\u00a9")
  expect_equal(text("CharFromInt(0)"), NA_character_)
})

test_that("date functions match the documented examples", {
  dates <- function(expression) format(evaluate(expression, type = "DateTime"), "%Y-%m-%d %H:%M:%S")
  expect_equal(dates("DateTimeAdd('2016-01-30', 1, 'month')"), "2016-02-29 00:00:00")
  expect_equal(dates("DateTimeAdd('2016-03-30', -1, 'months')"), "2016-02-29 00:00:00")
  expect_equal(dates("DateTimeAdd('2016-02-29 10:11:12', 1, 'year')"), "2017-02-28 10:11:12")
  expect_equal(dates("DateTimeAdd('2016-12-31 23:00:00', 1.5, 'hours')"), "2017-01-01 00:00:00")
  expect_equal(dates("DateTimeTrim('2016-12-07 16:03:00', 'year')"), "2016-01-01 00:00:00")
  expect_equal(dates("DateTimeTrim('2016-12-07 16:03:09', 'month')"), "2016-12-01 00:00:00")
  expect_equal(dates("DateTimeTrim('2016-02-07', 'lastofmonth')"), "2016-02-29 23:59:59")
  expect_equal(dates("DateTimeTrim('2016-12-07 15:59:59', 'hour')"), "2016-12-07 15:00:00")
  expect_equal(dates("DateTimeTrim('2016-12-07 15:59:59', 'day')"), "2016-12-07 00:00:00")
  expect_equal(dates("DateTimeTrim('2016-12-07 15:59:59', 'minutes')"), "2016-12-07 15:59:00")
  expect_equal(dates("ToDateTime(7000.354167)"), "1919-03-01 08:30:00")
  expect_equal(evaluate("ToDate(7000)", type = "Date"), as.Date("1919-03-01"))
  expect_equal(evaluate("ToDate('2020-10-31 12:00:00')", type = "Date"), as.Date("2020-10-31"))
  expect_equal(evaluate("ToDate('nonsense')", type = "Date"), as.Date(NA))
})

test_that("DateTimeDiff counts whole units", {
  expect_equal(evaluate("DateTimeDiff('2016-02-15 00:00:00', '2016-01-15 00:00:01', 'Months')"), 1)
  expect_equal(evaluate("DateTimeDiff('2016-02-14 23:59:59', '2016-01-15 00:00:00', 'Months')"), 0)
  expect_equal(evaluate("DateTimeDiff('2017-02-28', '2016-02-29', 'Months')"), 11)
  expect_equal(evaluate("DateTimeDiff('2012-02-29', '2011-03-01', 'years')"), 0)
  expect_equal(evaluate("DateTimeDiff('2016-01-01 00:59:59', '2016-01-01', 'Hours')"), 0)
  expect_equal(evaluate("DateTimeDiff('2024-01-01', '2024-03-15', 'days')"), -74)
  expect_equal(evaluate("DateTimeDiff('2024-01-01', '2024-03-15', 'months')"), -2)
})

test_that("dates are formatted and parsed", {
  text <- function(expression) evaluate(expression, type = "V_String")
  expect_equal(text("DateTimeFormat('2008-04-22', '%d-%m-%Y')"), "22-04-2008")
  expect_equal(text("DateTimeFormat('2008-04-22 13:05:00')"), "2008-04-22 13:05:00")
  parsed <- function(expression) format(evaluate(expression, type = "DateTime"), "%Y-%m-%d %H:%M:%S")
  expect_equal(parsed("DateTimeParse('2016/28-03', '%Y/%d-%m')"), "2016-03-28 00:00:00")
  expect_equal(parsed("DateTimeParse('03/2024', '%m/%Y')"), "2024-03-01 00:00:00")
  expect_equal(parsed("DateTimeParse('05-06-99', '%d-%m-%y')"), "1999-06-05 00:00:00")
  expect_equal(parsed("DateTimeParse('05-06-24 07:08', '%d-%m-%y %H:%M')"), "2024-06-05 07:08:00")
  expect_equal(parsed("DateTimeParse('nonsense', '%d-%m-%Y')"), NA_character_)
  soon <- as.numeric(format(Sys.Date(), "%Y")) + 30
  expect_equal(parsed(sprintf("DateTimeParse('01-01-%02d', '%%d-%%m-%%y')", soon %% 100)), paste0(soon, "-01-01 00:00:00"))
})

test_that("parts of dates and the current time work", {
  data <- cells(d = c("2017-11-05 16:07:09", NA))
  expect_equal(evaluate("DateTimeYear([d])", data), c(2017, NA))
  expect_equal(evaluate("DateTimeQuarter([d])", data), c(4, NA))
  expect_equal(evaluate("DateTimeMonth([d])", data), c(11, NA))
  expect_equal(evaluate("DateTimeDay([d])", data), c(5, NA))
  expect_equal(evaluate("DateTimeHour([d])", data), c(16, NA))
  expect_equal(evaluate("DateTimeMinutes([d])", data), c(7, NA))
  expect_equal(evaluate("DateTimeSeconds([d])", data), c(9, NA))
  expect_equal(evaluate("DateTimeHour('2017-03-24')"), 0)
  expect_true(abs(as.numeric(evaluate("DateTimeToday()", type = "Date") - Sys.Date())) <= 1)
  expect_lte(evaluate("DateTimeDiff(DateTimeNow(), DateTimeFirstOfMonth(), 'days')"), 31)
  expect_gte(evaluate("DateTimeDiff(DateTimeLastOfMonth(), DateTimeNow(), 'days')"), 0)
})

test_that("dates are compared with text constants", {
  data <- cells(d = c("2024-01-01", "2024-06-01", NA), t = c("2024-01-01 10:00:00", NA, "2024-06-01 00:00:00"))
  check <- function(expression) evaluate(expression, data, "Bool")
  expect_equal(check("[d] > '2024-02-01'"), c(FALSE, TRUE, FALSE))
  expect_equal(check("[d] = '2024-01-01'"), c(TRUE, FALSE, FALSE))
  expect_equal(check("[t] >= '2024-01-01 10:00:00'"), c(TRUE, FALSE, TRUE))
  expect_equal(check("[t] > [d]"), c(TRUE, FALSE, FALSE))
  expect_equal(check("[d] IN ('2024-06-01')"), c(FALSE, TRUE, FALSE))
  expect_equal(evaluate("IF IsNull([d]) THEN '2000-01-01' ELSE [d] ENDIF", data, "Date"), as.Date(c("2024-01-01", "2024-06-01", "2000-01-01")))
  expect_equal(evaluate("IF IsNull([d]) THEN 'none' ELSE [d] ENDIF", data, "V_String"), c("2024-01-01", "2024-06-01", "none"))
  expect_equal(evaluate("[d] + '!'", data, "V_String"), c("2024-01-01!", "2024-06-01!", "!"))
})

test_that("every function in the table is documented and callable", {
  known <- yxmd_supported("functions")
  expect_gt(nrow(known), 80)
  expect_false(anyNA(known))
  expect_true(all(c("function_name", "category", "r_code") %in% names(known)))
  entries <- function_table()
  expect_true(all(vapply(entries, function(e) e$min <= e$max, NA)))
})

test_that("every kind of function accepts a table without rows", {
  data <- cells(n = character(), t = character(), d = character())
  types <- c(n = "Double", t = "V_String", d = "DateTime")
  expressions <- c(
    "Round([n], 2) + Mod([n], 3) / [n]", "Average([n], 1)", "Median([n], 1)", "Min([n], 1)",
    "Length([t]) + FindString([t], 'a')", "CountWords([t])", "ToNumber([t])", "CharToInt([t])",
    "REGEX_CountMatches([t], 'a')", "DateTimeDiff([d], '2024-01-01', 'months')", "DateTimeYear([d])",
    "IIF([n] = 1 OR [t] = 'a', 1, [n])", "IIF([n] <= [n], 1, 2)", "Switch([n], 0, 1, 2)"
  )
  for (expression in expressions) {
    expect_equal(evaluate(expression, data, fields = types), numeric(), info = expression)
  }
  texts <- c(
    "Left([t], [n])", "Right([t], 2)", "Substring([t], [n], 1)", "TitleCase([t])", "PadLeft([t], 5, '0')",
    "Trim([t], 'a')", "Replace([t], [t], 'a')", "ReplaceChar([t], 'ab', 'c')", "ReverseString([t])",
    "GetWord([t], 0)", "REGEX_Replace([t], 'a', 'b')", "ToString([n])", "ToString([n], 2)",
    "[t] + 'a'", "[t] + [t]", "DateTimeFormat([d], '%Y')", "CharFromInt([n])", "StripQuotes([t])"
  )
  for (expression in texts) {
    expect_equal(evaluate(expression, data, "V_String", fields = types), character(), info = expression)
  }
  for (expression in c("DateTimeAdd([d], 1, 'month')", "DateTimeTrim([d], 'month')", "DateTimeParse([t], '%d-%m-%y')", "ToDateTime([n])")) {
    expect_equal(evaluate(expression, data, "DateTime", fields = types), as.POSIXct(character(), tz = "UTC"), info = expression)
  }
})
