people <- cells(
  id = c("1", "2", "3", "4"), name = c("Asha", "Ben", NA, "Chloe"),
  joined = c("2024-01-05", NA, "2023-12-31", "2024-02-29")
)

test_that("Text Input guesses types when the file does not give them", {
  data <- cells(
    whole = c("1", NA), number = c("1.5", "-2"), day = c("2024-01-05", NA),
    moment = c("2024-01-05 10:00:00", NA), code = c("007", "012"), empty = c(NA, NA)
  )
  out <- run_both(workflow_file(text_input(1, data)), "text_input_1")
  expect_equal(out$whole, c(1, NA))
  expect_equal(out$number, c(1.5, -2))
  expect_equal(out$day, as.Date(c("2024-01-05", NA)))
  expect_equal(out$moment, as.POSIXct(c("2024-01-05 10:00:00", NA), tz = "UTC"))
  expect_equal(out$code, c("007", "012"))
  expect_equal(out$empty, c(NA_character_, NA))
})

test_that("Text Input uses the types that Alteryx saved", {
  data <- cells(a = c("1", "0"), b = c("True", "False"), c = c("5", NA), d = NA)
  path <- workflow_file(text_input(1, data, c(a = "V_String:5", b = "Bool", c = "Int32", d = "Date")))
  out <- run_both(path, "text_input_1")
  expect_equal(out$a, c("1", "0"))
  expect_equal(out$b, c(TRUE, FALSE))
  expect_equal(out$c, c(5, NA))
  expect_equal(out$d, as.Date(c(NA, NA)))
})

test_that("empty tables work", {
  data <- cells(a = character(), b = character(), d = character(), t = character(), l = character())
  types <- c(a = "Double", b = "V_String", d = "Date", t = "DateTime", l = "Bool")
  path <- workflow_file(list(
    text_input(1, data, types),
    node(2, "formula", formula_config("x", "IF [a] > 1 THEN 'p' ELSE Left([b], 2) ENDIF", "V_String")),
    node(3, "filter", filter_config("[a] > 1")),
    node(4, "summarize", paste0(
      "<SummarizeFields><SummarizeField field=\"b\" action=\"GroupBy\" rename=\"b\"/>",
      "<SummarizeField field=\"a\" action=\"Sum\" rename=\"total\"/></SummarizeFields>"
    )),
    node(5, "record"), node(6, "unique", "<UniqueFields><Field field=\"b\"/></UniqueFields>")
  ), c("1 > 2", "2 > 3", "3:True > 4", "3:False > 5", "2 > 6"))
  out <- run_both(path, "formula_2")
  expect_equal(nrow(out), 0)
  expect_named(out, c("a", "b", "d", "t", "l", "x"))
  expect_equal(nrow(run_both(path, "summarize_4")), 0)
  expect_equal(names(run_both(path, "record_id_5"))[1], "RecordID")
  expect_equal(nrow(run_both(path, "unique_6")), 0)
})

test_that("a Text Input without rows and types works", {
  out <- run_both(workflow_file(text_input(1, cells(a = character()))), "text_input_1")
  expect_equal(out, data.frame(a = character()))
})

# Select ---------------------------------------------------------------------

run_select <- function(..., reorder = "False", data = people, fields = NULL) {
  path <- workflow_file(
    list(text_input(1, data, fields), node(2, "select", select_config(..., reorder = reorder))), "1 > 2"
  )
  run_both(path, "select_2")
}

test_that("Select drops, renames, reorders and converts", {
  rest <- "field=\"*Unknown\" selected=\"True\""
  no_rest <- "field=\"*Unknown\" selected=\"False\""
  expect_named(run_select("field=\"name\" selected=\"False\"", rest), c("id", "joined"))
  expect_named(run_select("field=\"name\" selected=\"True\" rename=\"who\"", rest), c("id", "who", "joined"))
  expect_named(run_select("field=\"name\" selected=\"True\"", no_rest), "name")
  expect_named(
    run_select("field=\"name\" selected=\"True\"", "field=\"joined\" selected=\"False\"", rest, reorder = "True"),
    c("name", "id")
  )
  expect_named(
    run_select(rest, "field=\"id\" selected=\"True\" rename=\"key\"", reorder = "True"),
    c("name", "joined", "key")
  )
  expect_equal(run_select(rest), run_select("field=\"ID\" selected=\"True\"", rest))

  swapped <- run_select(
    "field=\"id\" selected=\"True\" rename=\"name\"", "field=\"name\" selected=\"True\" rename=\"id\"", rest
  )
  expect_equal(swapped$name, 1:4)
  expect_equal(swapped$id, people$name)
})

test_that("Select converts types", {
  data <- cells(n = c("2.5", "-2.5"), t = c("12.9", "x"), d = c("2024-01-05", NA), b = c("True", NA))
  types <- c(n = "Double", t = "V_String:10", d = "Date", b = "Bool")
  convert <- function(field, type, size = "") {
    run_select(
      paste0("field=\"", field, "\" selected=\"True\" type=\"", type, "\" size=\"", size, "\""),
      "field=\"*Unknown\" selected=\"False\"",
      data = data, fields = types
    )[[1]]
  }
  expect_equal(convert("n", "Int32"), c(3, -3))
  expect_equal(convert("t", "Int32"), c(12, NA))
  expect_equal(convert("t", "Double"), c(12.9, NA))
  expect_equal(convert("t", "V_String", "2"), c("12", "x"))
  expect_equal(convert("t", "V_String", "50"), c("12.9", "x"))
  expect_equal(convert("n", "V_String", "50"), c("2.5", "-2.5"))
  expect_equal(convert("n", "Bool"), c(TRUE, TRUE))
  expect_equal(convert("t", "Bool"), c(TRUE, FALSE))
  expect_equal(convert("d", "V_String"), c("2024-01-05", NA))
  expect_equal(convert("d", "DateTime"), as.POSIXct(c("2024-01-05", NA), tz = "UTC"))
  expect_equal(convert("b", "V_String"), c("True", NA))
  expect_equal(convert("b", "Double"), c(1, NA))
  expect_equal(convert("n", "FixedDecimal", "19.0"), c(2, -2))
})

test_that("Select reports what it cannot do", {
  path <- workflow_file(list(text_input(1, people), node(2, "select", select_config(
    "field=\"gone\" selected=\"True\"", "field=\"id\" selected=\"True\" rename=\"name\"",
    "field=\"joined\" selected=\"True\" type=\"SpatialObj\""
  ))), "1 > 2")
  expect_warning(script <- yxmd_to_r(path), "both be called name", class = "yxmd_todo_warning")
  issues <- attr(script, "issues")
  expect_match(issues$message, "no longer in the data: gone", all = FALSE)
  expect_match(issues$message, "SpatialObj", all = FALSE)
})

# Filter ---------------------------------------------------------------------

test_that("Filter gives both outputs, and nulls go to False", {
  path <- workflow_file(
    list(
      text_input(1, cells(a = c("1", "5", NA))), node(2, "filter", filter_config("[a] > 2")),
      node(3, "browse"), node(4, "browse")
    ), c("1 > 2", "2:True > 3", "2:False > 4")
  )
  expect_equal(run_both(path, "filter_2_true")$a, 5)
  expect_equal(run_both(path, "filter_2_false")$a, c(1, NA))
})

test_that("Filter writes only the output that is used", {
  one <- function(anchor, expression = "[a] > 2") {
    path <- workflow_file(
      list(text_input(1, cells(a = c("1", "5", NA))), node(2, "filter", filter_config(expression)), node(3, "record")),
      c("1 > 2", paste0("2:", anchor, " > 3"))
    )
    run_both(path, "record_id_3")$a
  }
  expect_equal(one("True"), 5)
  expect_equal(one("False"), c(1, NA))
  expect_equal(one("True", "1 = 1"), c(1, 5, NA))
  expect_equal(one("False", "1 = 1"), numeric())
  expect_equal(one("True", "[a] > 0 AND [a] < 1000000 AND ([a] = 5 OR [a] = 123456 OR [a] = 654321 OR [a] = 1)"), c(1, 5))
})

test_that("a constant filter works with both outputs", {
  path <- workflow_file(list(text_input(1, people), node(2, "filter", filter_config("True"))), "1 > 2")
  expect_equal(nrow(run_both(path, "filter_2_true")), 4)
  expect_equal(nrow(run_both(path, "filter_2_false")), 0)
})

test_that("basic filters work", {
  basic <- function(field, operator, operand = "") {
    config <- paste0(
      "<Mode>Simple</Mode><Simple><Operator>", xml_escape(operator), "</Operator><Field>", field,
      "</Field><Operands><Operand>", operand, "</Operand></Operands></Simple>"
    )
    path <- workflow_file(
      list(text_input(1, people), node(2, "filter", config), node(3, "browse")), c("1 > 2", "2:True > 3")
    )
    run_both(path, "filter_2_true")$id
  }
  expect_equal(basic("id", ">=", "3"), 3:4)
  expect_equal(basic("id", "=", "3"), 3)
  expect_equal(basic("id", "!=", "3"), c(1, 2, 4))
  expect_equal(basic("name", "=", "Ben"), 2)
  expect_equal(basic("name", "Contains", "h"), c(1, 4))
  expect_equal(basic("name", "NotContains", "h"), 2:3)
  expect_equal(basic("name", "IsNull"), 3)
  expect_equal(basic("name", "IsNotNull"), c(1, 2, 4))
  expect_equal(basic("name", "IsEmpty"), 3)
  expect_equal(basic("name", "IsNotEmpty"), c(1, 2, 4))
  expect_equal(basic("joined", ">", "2024-01-01"), c(1, 4))
  expect_warning(
    yxmd_to_r(workflow_file(list(text_input(1, people), node(2, "filter", "<Mode>Simple</Mode><Simple><Operator>DateRange</Operator><Field>joined</Field></Simple>")), "1 > 2")),
    "basic filter"
  )
})

test_that("basic True and False filters work", {
  data <- cells(b = c("True", "False", NA))
  for (operator in c("IsTrue", "IsFalse")) {
    path <- workflow_file(list(
      text_input(1, data, c(b = "Bool")),
      node(2, "filter", paste0("<Mode>Simple</Mode><Simple><Operator>", operator, "</Operator><Field>b</Field></Simple>")),
      node(3, "browse")
    ), c("1 > 2", "2:True > 3"))
    expect_equal(run_both(path, "filter_2_true")$b, operator == "IsTrue")
  }
})

# Formula --------------------------------------------------------------------

test_that("Formula steps see earlier results and keep column order", {
  config <- formula_config(
    c("double", "id", "check"), c("[id] * 2", "[id] + 100", "[id] - [double]"), "Int32"
  )
  out <- run_both(workflow_file(list(text_input(1, people), node(2, "formula", config)), "1 > 2"), "formula_2")
  expect_named(out, c("id", "name", "joined", "double", "check"))
  expect_equal(out$double, c(2, 4, 6, 8))
  expect_equal(out$check, c(99, 98, 97, 96))
})

test_that("Formula applies the field type", {
  expect_equal(evaluate("2.6", type = "Int32"), 3)
  expect_equal(evaluate("'3.7'", type = "Int64"), 3)
  expect_equal(evaluate("Null()", type = "Int32"), NA_real_)
  expect_equal(evaluate("Null()", type = "V_String"), NA_character_)
  expect_equal(evaluate("Null()", type = "Date"), as.Date(NA))
  expect_equal(evaluate("'abcdef'", type = "String", size = "3"), "abc")
  expect_equal(evaluate("[a]", cells(a = "abcdef"), "V_WString", "4"), "abcd")
  expect_equal(evaluate("[a]", cells(a = "abc"), "V_WString", "4"), "abc")
  expect_equal(evaluate("5", type = "V_String"), "5")
  expect_equal(evaluate("'2024-03-01'", type = "Date"), as.Date("2024-03-01"))
  expect_equal(evaluate("1.23456", type = "FixedDecimal", size = "19.2"), 1.23)
  expect_equal(evaluate("Null()", type = ""), NA)
})

test_that("switched-off formulas are skipped with a note", {
  config <- formula_config(c("x", "y"), "1", enabled = c("False", "True"))
  script <- yxmd_to_r(workflow_file(list(text_input(1, people), node(2, "formula", config)), "1 > 2"))
  expect_match(script, "NOTE: Skipped formulas that are switched off: x", all = FALSE)
  expect_no_match(script, "x = 1")
})

test_that("user constants are filled in", {
  extra <- paste0(
    "<Properties><Constants><Constant><Namespace>User</Namespace><Name>Rate</Name><Value>2</Value></Constant>",
    "<Constant><Namespace>User</Namespace><Name>Who</Name><Value>Ben</Value></Constant></Constants></Properties>"
  )
  config <- formula_config(c("a", "b", "c"), c("[id] * [User.Rate]", "[%User.Who%]", "'Hi %User.Who%'"), c("Double", "V_String", "V_String"))
  out <- run_both(workflow_file(list(text_input(1, people), node(2, "formula", config)), "1 > 2", extra), "formula_2")
  expect_equal(out$a, c(2, 4, 6, 8))
  expect_equal(out$b, rep("Ben", 4))
  expect_equal(out$c, rep("Hi Ben", 4))
})

# Join -----------------------------------------------------------------------

orders <- cells(id = c("2", "1", "9", NA, "2"), item = c("b", "a", "z", "n", "c"))
stock <- cells(id = c("1", "2", "3", NA), item = c("A", "B", "C", "N"), place = c("x", "y", "w", "v"))

test_that("Join gives all three outputs with Right_ names, sorted by key", {
  path <- workflow_file(list(text_input(1, orders), text_input(2, stock), node(3, "join", join_config("id"))),
    c("1 > 3:Left", "2 > 3:Right"))
  joined <- run_both(path, "join_3")
  expect_named(joined, c("id", "item", "Right_id", "Right_item", "place"))
  expect_equal(joined$id, c(NA, 1, 2, 2))
  expect_equal(joined$item, c("n", "a", "b", "c"))
  expect_equal(joined$Right_id, c(NA, 1, 2, 2))
  expect_equal(joined$place, c("v", "x", "y", "y"))
  expect_equal(run_both(path, "join_3_left_only"), data.frame(id = 9, item = "z"))
  expect_equal(run_both(path, "join_3_right_only"), data.frame(id = 3, item = "C", place = "w"))
  unsorted <- run_both(path, "join_3", match_order = FALSE)
  expect_equal(unsorted$id, c(2, 1, NA, 2))
})

test_that("Join works with several keys that have different names", {
  other <- cells(key = c("1", "2"), kind = c("a", "zz"), extra = c("p", "q"))
  path <- workflow_file(
    list(text_input(1, orders), text_input(2, other), node(3, "join", join_config(c("id", "item"), c("key", "kind")))),
    c("1 > 3:Left", "2 > 3:Right")
  )
  expect_equal(run_both(path, "join_3"), data.frame(id = 1, item = "a", key = 1, kind = "a", extra = "p"))
  expect_equal(run_both(path, "join_3_left_only")$id, c(NA, 2, 2, 9))
  expect_equal(run_both(path, "join_3_right_only")$key, 2)
})

test_that("many-to-many joins give all combinations", {
  twice <- cells(id = c("2", "2"), v = c("p", "q"))
  path <- workflow_file(list(text_input(1, orders), text_input(2, twice), node(3, "join", join_config("id"))),
    c("1 > 3:Left", "2 > 3:Right"))
  expect_equal(run_both(path, "join_3")$v, c("p", "q", "p", "q"))
})

test_that("Join applies its field settings", {
  select <- select_config(
    "field=\"Left_item\" selected=\"True\" rename=\"ordered\" input=\"Left_\"",
    "field=\"Right_id\" selected=\"False\" rename=\"Right_id\" input=\"Right_\"",
    "field=\"Right_place\" selected=\"True\" rename=\"where\" input=\"Right_\"",
    "field=\"Right_item\" selected=\"False\"",
    "field=\"*Unknown\" selected=\"True\""
  )
  path <- workflow_file(list(text_input(1, orders), text_input(2, stock), node(3, "join", join_config("id", select = select))),
    c("1 > 3:Left", "2 > 3:Right"))
  expect_named(run_both(path, "join_3"), c("id", "ordered", "where"))
})

test_that("Join by position pairs rows", {
  for (swap in c(FALSE, TRUE)) {
    links <- if (swap) c("2 > 3:Left", "1 > 3:Right") else c("1 > 3:Left", "2 > 3:Right")
    path <- workflow_file(
      list(text_input(1, orders), text_input(2, stock), node(3, "join", attrs = "joinByRecordPos=\"True\"")), links
    )
    joined <- run_both(path, "join_3")
    expect_equal(nrow(joined), 4)
    expect_equal(nrow(run_both(path, "join_3_left_only")), if (swap) 0 else 1)
    expect_equal(nrow(run_both(path, "join_3_right_only")), if (swap) 1 else 0)
    expect_true(all(c("Right_id", "Right_item") %in% names(joined)))
  }
  apart <- workflow_file(
    list(text_input(1, cells(a = "1")), text_input(2, cells(b = "2")), node(3, "join", attrs = "joinByRecordPos=\"True\"")),
    c("1 > 3:Left", "2 > 3:Right")
  )
  expect_equal(run_both(apart, "join_3"), data.frame(a = 1, b = 2))
})

test_that("Join reports missing keys and different key types", {
  tools <- function(config) list(text_input(1, orders), text_input(2, stock), node(3, "join", config))
  links <- c("1 > 3:Left", "2 > 3:Right")
  expect_warning(yxmd_to_r(workflow_file(tools(""), links)), "join fields are not set")
  expect_warning(yxmd_to_r(workflow_file(tools(join_config("id", "place")), links)), "different types")
})

# Union ----------------------------------------------------------------------

test_that("Union by name fills missing columns and follows the connection order", {
  a <- cells(x = c("1", "2"), y = c("p", "q"))
  b <- cells(y = "r", z = "9")
  path <- workflow_file(list(text_input(1, a), text_input(2, b), node(3, "union", "<Mode>ByName</Mode>")),
    c("#2 1 > 3", "#1 2 > 3"))
  out <- run_both(path, "union_3")
  expect_equal(out, data.frame(y = c("r", "p", "q"), z = c(9, NA, NA), x = c(NA, 1, 2)))
  common <- workflow_file(list(
    text_input(1, a), text_input(2, b),
    node(3, "union", "<Mode>ByName</Mode><ByName_OutputMode>Subset</ByName_OutputMode>")
  ), c("#1 1 > 3", "#2 2 > 3"))
  expect_equal(run_both(common, "union_3"), data.frame(y = c("p", "q", "r")))
})

test_that("Union by position uses the first names", {
  a <- cells(x = c("1", "2"))
  b <- cells(q = "3", w = "extra")
  path <- workflow_file(list(text_input(1, a), text_input(2, b), node(3, "union", "<Mode>ByPos</Mode>")),
    c("#1 1 > 3", "#2 2 > 3"))
  expect_equal(run_both(path, "union_3"), data.frame(x = 1:3 + 0, w = c(NA, NA, "extra")))
})

test_that("Union turns columns of different types into text and reports it", {
  tools <- list(text_input(1, cells(x = "1")), text_input(2, cells(x = "a")), node(3, "union", "<Mode>ByName</Mode>"))
  path <- workflow_file(tools, c("#1 1 > 3", "#2 2 > 3"))
  expect_warning(yxmd_to_r(path), "different types")
  expect_equal(suppressWarnings(run_both(path, "union_3")$x), c("1", "a"))
})

test_that("Union reports settings that it cannot convert", {
  check <- function(config, message) {
    tools <- list(text_input(1, orders), text_input(2, stock), node(3, "union", config))
    expect_warning(yxmd_to_r(workflow_file(tools, c("#1 1 > 3", "#2 2 > 3"))), message)
  }
  check("<Mode>Manual</Mode>", "manually arranged")
  check("<Mode>ByName</Mode><SetOutputOrder value=\"True\"/>", "output order")
  check("<Mode>ByPos</Mode><ByName_OutputMode>Subset</ByName_OutputMode>", "shared columns")
})

# Summarize ------------------------------------------------------------------

run_summary <- function(data, ..., fields = NULL) {
  path <- workflow_file(
    list(text_input(1, data, fields), node(2, "summarize", summarize_config(...))), "1 > 2"
  )
  run_both(path, "summarize_2")
}
sales <- cells(
  g = c("b", "a", "b", NA, "a", "B"), v = c("4", "1", "2", "8", NA, NA),
  t = c("x", "yy", "x", NA, "", "zzz")
)

test_that("number actions skip nulls and sort groups with nulls first", {
  out <- run_summary(sales, c("g", rep("v", 6)), c("GroupBy", "Sum", "Avg", "Min", "Max", "Median", "Product"))
  expect_equal(out$GroupBy_g, c(NA, "B", "a", "b"))
  expect_equal(out$Sum_v, c(8, NA, 1, 6))
  expect_equal(out$Avg_v, c(8, NA, 1, 3))
  expect_equal(out$Min_v, c(8, NA, 1, 2))
  expect_equal(out$Max_v, c(8, NA, 1, 4))
  expect_equal(out$Median_v, c(8, NA, 1, 3))
  expect_equal(out$Product_v, c(8, NA, 1, 8))
})

test_that("counts and text actions work", {
  actions <- c(
    "Count", "CountNonNull", "CountNull", "CountDistinct", "CountDistinctNonNull", "CountBlank",
    "CountNonBlank", "First", "Last", "Min", "Max", "Mode", "Longest", "Shortest", "Concat"
  )
  out <- run_summary(
    cells(t = c("x", "yy", NA, "x", "Z")), "t", actions, fields = c(t = "V_String:5")
  )
  expect_equal(unlist(out[1:7], use.names = FALSE), c(5, 4, 1, 4, 3, 1, 4))
  expect_equal(
    unlist(out[8:15], use.names = FALSE), c("x", "Z", "Z", "yy", "x", "yy", "x", "x,yy,x,Z")
  )
})

test_that("spread actions work and unknown percentiles are reported", {
  data <- cells(v = as.character(1:5))
  out <- run_summary(data, "v", c("StdDev", "Variance", "Mode"))
  expect_equal(out, data.frame(StdDev_v = sd(1:5), Variance_v = 2.5, Mode_v = 1))
  out <- run_summary(data, "v", "Percentile", "p", "<Properties><PercentileValue>25</PercentileValue></Properties>")
  expect_equal(out$p, 2)
  path <- workflow_file(list(text_input(1, data), node(2, "summarize", summarize_config("v", "Percentile"))), "1 > 2")
  expect_warning(yxmd_to_r(path), "percentile setting")
})

test_that("Concat uses its separator, start and end", {
  inner <- "<Concat_Start>[</Concat_Start><Separator>\\n</Separator><Concat_End>]</Concat_End>"
  out <- run_summary(sales, "t", "Concat", "all", inner, fields = c(g = "V_String", v = "Double", t = "V_String"))
  expect_equal(out$all, "[x\nyy\nx\nzzz]")
})

test_that("results can reuse input names, and columns follow the settings", {
  out <- run_summary(sales, c("v", "g", "v"), c("Sum", "GroupBy", "Max"), c("v", "group", "top"))
  expect_equal(out, data.frame(v = c(8, NA, 1, 6), group = c(NA, "B", "a", "b"), top = c(8, NA, 1, 4)))
  swapped <- run_summary(sales, c("g", "v"), c("GroupBy", "Sum"), c("v", "g"))
  expect_equal(swapped, data.frame(v = c(NA, "B", "a", "b"), g = c(8, NA, 1, 6)))
})

test_that("grouping alone gives the distinct groups", {
  expect_equal(run_summary(sales, "g", "GroupBy", "g"), data.frame(g = c(NA, "B", "a", "b")))
})

test_that("the count of a count stays correct", {
  path <- workflow_file(list(
    text_input(1, sales), node(2, "summarize", summarize_config(c("g", "v"), c("GroupBy", "Count"), c("g", "n"))),
    node(3, "summarize", summarize_config("n", c("Sum", "Median", "Max"))),
    node(4, "formula", formula_config("k", "IIF([n] > 1, [n], 0.5)"))
  ), c("1 > 2", "2 > 3", "2 > 4"))
  expect_equal(run_both(path, "summarize_3"), data.frame(Sum_n = 6, Median_n = 1.5, Max_n = 2))
  expect_equal(run_both(path, "formula_4")$k, c(0.5, 0.5, 2, 2))
})

test_that("Summarize reports what it cannot do", {
  check <- function(config, message) {
    expect_warning(yxmd_to_r(workflow_file(list(text_input(1, sales), node(2, "summarize", config)), "1 > 2")), message)
  }
  check("", "No summarize actions")
  check(summarize_config("v", "SpatialObjCombine"), "action \"SpatialObjCombine\"")
  check(summarize_config("t", "Sum"), "not a number")
  check(summarize_config(c("v", "v"), c("Sum", "Max"), "x"), "both called x")
})

# Sort, Unique, Sample, Record ID ----------------------------------------------

test_that("Sort puts nulls first and uses character codes", {
  data <- cells(t = c("b", "A", NA, "a", "B"), n = c("1", "2", "3", "4", "5"))
  sorted <- function(config) {
    run_both(workflow_file(list(text_input(1, data), node(2, "sort", config)), "1 > 2"), "sort_2")
  }
  config <- function(order, locale = "0", field = "t") {
    paste0("<SortInfo locale=\"", locale, "\"><Field field=\"", field, "\" order=\"", order, "\"/></SortInfo>")
  }
  expect_equal(sorted(config("Ascending"))$t, c(NA, "A", "B", "a", "b"))
  expect_equal(sorted(config("Descending"))$t, c("b", "a", "B", "A", NA))
  expect_equal(sorted(config("Ascending", "1033"))$t, c(NA, "a", "A", "b", "B"))
  expect_equal(sorted(config("Descending", "1033"))$t, c("B", "b", "A", "a", NA))
  expect_equal(sorted(config("Descending", "1033", "n"))$n, 5:1)
  expect_equal(sorted("")$n, 1:5)
})

test_that("Sort uses several fields", {
  data <- cells(a = c("1", "2", "1", "2"), b = c("x", "y", "z", "w"))
  config <- "<SortInfo locale=\"0\"><Field field=\"a\" order=\"Descending\"/><Field field=\"b\" order=\"Ascending\"/></SortInfo>"
  out <- run_both(workflow_file(list(text_input(1, data), node(2, "sort", config)), "1 > 2"), "sort_2")
  expect_equal(out$b, c("w", "y", "x", "z"))
})

test_that("Unique splits first rows and repeats", {
  data <- cells(k = c("b", "a", "b", NA, NA), v = c("1", "2", "3", "4", "5"))
  config <- "<UniqueFields><Field field=\"k\"/></UniqueFields>"
  path <- workflow_file(list(text_input(1, data), node(2, "unique", config)), "1 > 2")
  expect_equal(run_both(path, "unique_2")$v, c(4, 2, 1))
  expect_equal(run_both(path, "unique_2_duplicates")$v, c(5, 3))
  expect_equal(run_both(path, "unique_2", match_order = FALSE)$v, c(1, 2, 4))
  expect_warning(yxmd_to_r(workflow_file(list(text_input(1, data), node(2, "unique")), "1 > 2")), "No unique fields")
})

test_that("Sample supports all modes, with and without groups", {
  data <- cells(g = c("a", "b", "a", "a", "b", "a"), h = "k", v = as.character(1:6))
  take <- function(mode, n, groups = character()) {
    config <- paste0(
      "<Mode>", mode, "</Mode><N>", n, "</N><GroupFields>",
      paste0("<Field name=\"", groups, "\"/>", collapse = "")[length(groups) > 0], "</GroupFields>"
    )
    run_both(workflow_file(list(text_input(1, data), node(2, "sample", config)), "1 > 2"), "sample_2")$v
  }
  expect_equal(take("First", 2), 1:2)
  expect_equal(take("First", 1, "g"), 1:2)
  expect_equal(take("First", 1, c("g", "h")), 1:2)
  expect_equal(take("Last", 2), 5:6)
  expect_equal(take("Last", 1, "g"), 5:6)
  expect_equal(take("Last", 2, c("g", "h")), c(2, 4, 5, 6))
  expect_equal(take("Skip", 4), 5:6)
  expect_equal(take("Skip", 1, "g"), c(3, 4, 5, 6))
  expect_equal(take("Sample", 3), c(1, 4))
  expect_equal(take("Sample", 1), 1:6)
  expect_equal(take("Sample", 2, "g"), c(1, 2, 4))
  expect_equal(take("NPercent", 50), 1:3)
  expect_equal(take("NPercent", 50, "g"), 1:3)
  expect_equal(take("Random", 1), 1:6)
  expect_warning(
    yxmd_to_r(workflow_file(list(text_input(1, data), node(2, "sample", "<Mode>Odd</Mode>")), "1 > 2")),
    "sampling mode"
  )
})

test_that("Record ID numbers rows", {
  number <- function(...) {
    run_both(workflow_file(list(text_input(1, people), node(2, "record", paste0(...))), "1 > 2"), "record_id_2")
  }
  expect_equal(number()$RecordID, 1:4)
  expect_equal(names(number())[1], "RecordID")
  out <- number("<FieldName>Row no.</FieldName><StartValue>10</StartValue><Position>1</Position>")
  expect_equal(out[["Row no."]], 10:13)
  expect_equal(names(out)[4], "Row no.")
  expect_equal(number("<StartValue>0</StartValue>")$RecordID, 0:3)
  expect_equal(number("<FieldType>String</FieldType><FieldSize>4</FieldSize>")$RecordID, c("0001", "0002", "0003", "0004"))
  expect_warning(
    expect_warning(out <- number("<FieldName>name</FieldName>"), "already exists"), "already exists"
  )
  expect_equal(out$name, 1:4)
  expect_equal(names(out)[1], "name")
  group <- "<GroupFields><Field name=\"id\"/></GroupFields>"
  expect_warning(expect_warning(number(group), "per group"), "per group")
})

# Column names ----------------------------------------------------------------

test_that("unusual column names and values survive every step", {
  odd <- c("Sales (EUR) %", "a`b", "back\\slash", "key", "if", "\u00e9t\u00e9 \u65e5", "size", "pi", "_x")
  data <- as.data.frame(as.list(as.character(seq_along(odd))), stringsAsFactors = FALSE)
  names(data) <- odd
  data <- rbind(data, data)
  data[["\u00e9t\u00e9 \u65e5"]] <- c("\u65e5\u672c \"q\" \\n", "tab\there & <x>")
  path <- workflow_file(list(
    text_input(1, data),
    node(2, "formula", formula_config(c("new col!", "a`b"), c("[Sales (EUR) %] + [back\\slash] * PI()", "[a`b] + 1"))),
    node(3, "filter", filter_config("[if] = 5 AND [\u00e9t\u00e9 \u65e5] != 'x\"y\\'")),
    node(4, "unique", paste0("<UniqueFields>", paste0("<Field field=\"", odd, "\"/>", collapse = ""), "</UniqueFields>")),
    node(5, "sample", "<Mode>NPercent</Mode><N>100</N><GroupFields><Field name=\"size\"/></GroupFields>"),
    node(6, "summarize", summarize_config(c("a`b", "key", "\u00e9t\u00e9 \u65e5"), c("GroupBy", "Sum", "Concat"), c("a`b", "key", "x y"))),
    node(7, "select", select_config("field=\"a`b\" selected=\"True\" rename=\"back\\slash 2\"", "field=\"*Unknown\" selected=\"True\"")),
    node(8, "join", join_config("back\\slash 2", "pi"))
  ), c("1 > 2", "2 > 3", "3:True > 4", "4 > 5", "4:Unique > 5", "5 > 6", "6 > 7", "7 > 8:Left", "2 > 8:Right"))
  out <- run_both(path, "formula_2")
  expect_named(out, c(odd, "new col!"))
  expect_equal(out[["\u00e9t\u00e9 \u65e5"]], data[["\u00e9t\u00e9 \u65e5"]])
  expect_equal(out[["new col!"]], rep(1 + 3 * pi, 2))
  expect_equal(run_both(path, "summarize_6")$key, 8)
  joined <- run_both(path, "join_8")
  expect_equal(names(joined)[1:4], c("back\\slash 2", "key", "x y", "Sales (EUR) %"))
  expect_equal(nrow(joined), 0)
})

test_that("join fields that data.table cannot read are reported", {
  data <- cells(`a>b` = "1", v = "2")
  path <- workflow_file(list(text_input(1, data), text_input(2, data), node(3, "join", join_config("a&gt;b"))),
    c("1 > 3:Left", "2 > 3:Right"))
  expect_warning(yxmd_to_r(path, "data.table"), "cannot join on")
  skip_if_no_styles()
  expect_equal(nrow(run_script(yxmd_to_r(path))$join_3), 1)
})

test_that("column names that dplyr reserves are reported", {
  path <- workflow_file(list(text_input(1, people), node(2, "formula", formula_config(".by", "1"))), "1 > 2")
  expect_warning(yxmd_to_r(path), "dplyr cannot create")
  expect_no_warning(yxmd_to_r(path, "data.table"))
})

test_that("field names are matched without regard to case", {
  path <- workflow_file(list(text_input(1, people), node(2, "formula", formula_config("ID", "[Id] + 1"))), "1 > 2")
  expect_equal(run_both(path, "formula_2")$id, 2:5)
})
