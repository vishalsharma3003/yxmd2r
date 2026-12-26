example <- function(name = "regional_sales") {
  system.file("extdata", paste0(name, ".yxmd"), package = "yxmd2r")
}

test_that("the example gives the expected totals in both styles", {
  out <- run_both(example(), "sort_7")
  expect_equal(out, data.frame(Region = c("North", "South"), Total_Sales = c(651.5, 250.5), Orders = c(3, 2)))
  expect_equal(run_both(example(), "join_5_left_only")$StoreID, "S9")
})

test_that("scripts are valid R and list their steps", {
  for (style in c("tidyverse", "data.table")) {
    script <- yxmd_to_r(read_yxmd(example()), style)
    expect_s3_class(script, "yxmd_script")
    expect_no_error(parse(text = script))
    expect_true(all(nchar(script[!grepl("^#", script)]) <= 100))
    steps <- attr(script, "steps")
    expect_equal(steps$tool_id, as.character(1:7))
    expect_match(script[steps$first_line[3]], "[3] Filter: Orders with units", fixed = TRUE)
    expect_match(script[steps$last_line[7]], "Total_Sales")
    expect_equal(nrow(attr(script, "issues")), 0)
    expect_output(print(script), "library\\(")
  }
})

test_that("tools run in the order of the connections, not of their IDs", {
  path <- workflow_file(list(
    node(1, "sort", "<SortInfo><Field field=\"a\" order=\"Descending\"/></SortInfo>"),
    node(2, "record"), text_input(3, cells(a = c("1", "2")))
  ), c("2 > 1", "3 > 2"))
  expect_equal(attr(yxmd_to_r(path), "steps")$tool_id, c("3", "2", "1"))
  expect_equal(run_both(path, "sort_1")$a, c(2, 1))
})

test_that("scripts can be saved, and files are not replaced by accident", {
  file <- tempfile(fileext = ".R")
  expect_invisible(yxmd_to_r(example(), path = file))
  expect_equal(readLines(file), as.character(yxmd_to_r(example())))
  expect_error(yxmd_to_r(example(), path = file), "already exists")
  expect_no_error(yxmd_to_r(example(), path = file, overwrite = TRUE))
  expect_error(yxmd_to_r(example(), path = c("a", "b")), "single file path")
  expect_error(yxmd_to_r(example(), overwrite = NA), "TRUE or FALSE")
  expect_error(yxmd_to_r(example(), style = "base"), "should be one of")
})

test_that("a script for an unsupported tool stops, unless told to go on", {
  expect_warning(script <- yxmd_to_r(example("needs_work")), "Multi Row Formula", class = "yxmd_todo_warning")
  expect_match(script, "# TODO: The function DateTimeWorkDays\\(\\)", all = FALSE)
  expect_match(script, "# Not finished: 2 items", all = FALSE)
  skip_if_no_styles()
  expect_error(run_script(script), "Not converted from Alteryx")
  for (style in c("tidyverse", "data.table")) {
    script <- suppressWarnings(yxmd_to_r(example("needs_work"), style, unsupported = "passthrough"))
    messages <- capture_warnings(env <- run_script(script))
    expect_match(messages, "Multi Row Formula", all = FALSE)
    expect_equal(env$sort_4$WorkDays, c(NA, NA, NA))
    expect_equal(env$filter_5_true$Name, "Asha")
  }
})

test_that("unsupported tools keep their outputs apart", {
  tools <- list(
    node(1, "Other.Splitter"), node(2, "record"), node(3, "record"), text_input(4, cells(a = "1")),
    node(5, "Other.Source"), node(6, "browse")
  )
  path <- workflow_file(tools, c("4 > 1", "1:Big > 2", "1:Small > 3", "5 > 6"))
  for (style in c("tidyverse", "data.table")) {
    script <- suppressWarnings(yxmd_to_r(path, style, unsupported = "passthrough"))
    expect_match(script, "splitter_1_Big <- text_input_4", all = FALSE)
    skip_if_no_styles()
    env <- suppressWarnings(run_script(script))
    expect_equal(nrow(env$record_id_3), 1)
    expect_equal(nrow(env$source_5), 0)
  }
  expect_match(suppressWarnings(yxmd_to_r(path)), "splitter_1_Small <- ax_todo", all = FALSE)
})

test_that("many problems are shortened in the warning", {
  tools <- lapply(1:12, function(i) node(i, "multirow"))
  expect_warning(yxmd_to_r(workflow_file(tools)), "and 2 more")
})

test_that("disabled tools and tools without data are skipped with a note", {
  inner <- text_input(2, cells(a = "2"))
  path <- workflow_file(list(
    text_input(1, cells(a = "1")), node(9, "container", "<Disabled value=\"True\"/>", children = inner),
    node(3, "record"), node(4, "union", "<Mode>ByName</Mode>"), node(5, "record"), node(6, "join", join_config("a"))
  ), c("2 > 3", "#1 1 > 4", "#2 2 > 4", "1 > 6:Left"))
  expect_no_warning(script <- yxmd_to_r(path))
  issues <- attr(script, "issues")
  expect_match(issues$message[issues$tool_id == "2"], "disabled")
  expect_match(issues$message[issues$tool_id == "3"], "the tool before it was skipped")
  expect_match(issues$message[issues$tool_id == "4"], "left out")
  expect_match(issues$message[issues$tool_id == "5"], "nothing is connected")
  expect_match(issues$message[issues$tool_id == "6"], "gets no data")
  expect_equal(run_both(path, "union_4")$a, 1)
})

test_that("loops in the connections are reported", {
  path <- workflow_file(list(node(1, "record"), node(2, "record"), text_input(3, cells(a = "1"))), c("1 > 2", "2 > 1"))
  expect_warning(script <- yxmd_to_r(path), "loop of connections")
  expect_equal(attr(script, "steps")$tool_id, c("3", "1", "2"))
})

test_that("a second connection into a single input is reported", {
  path <- workflow_file(list(text_input(1, cells(a = "1")), text_input(2, cells(a = "2")), node(3, "record")), c("1 > 3", "2 > 3"))
  expect_warning(yxmd_to_r(path), "Only the first of 2 connections")
})

test_that("an empty workflow gives a script without steps", {
  for (path in c(workflow_file(list()), workflow_file(node(1, "comment")))) {
    script <- yxmd_to_r(path)
    expect_match(script, "no tools that produce R code", all = FALSE)
    expect_equal(nrow(attr(script, "steps")), 0)
  }
})

test_that("expressions that cannot be converted give a TODO and a stop", {
  check <- function(expression, message, type = "Double") {
    path <- workflow_file(list(text_input(1, cells(n = "1", t = "x", d = "2024-01-01")), node(2, "formula", formula_config("r", expression, type))), "1 > 2")
    for (style in c("tidyverse", "data.table")) {
      expect_warning(script <- yxmd_to_r(path, style), message)
      expect_no_error(parse(text = script))
    }
    invisible(script)
  }
  expect_match(check("[n] + ", "could not be read"), "ax_todo\\(", all = FALSE)
  expect_match(check("Soundex([t])", "function Soundex"), "ax_todo\\(", all = FALSE)
  check("Left([t])", "given 1 argument,")
  check("Switch([n], 1, 2)", "no result")
  check("[Missing] + 1", "not in the incoming data")
  check("[Row-1:n]", "special field")
  check("[Engine.Version]", "workflow constant")
  check("'%Engine.TempFilePath%'", "no value here", "V_String")
  check("REGEX_Match([t], [t])", "not a fixed text", "Bool")
  check("ReplaceChar([t], [t], 'a')", "ReplaceChar")
  check("ToString([n], 1, [n])", "ToString")
  check("DateTimeFormat([d], '%Z')", "format code %Z", "V_String")
  check("DateTimeParse([t], '%U')", "format code %U", "DateTime")
  check("DateTimeAdd([d], 1, 'eons')", "unit \"eons\"", "DateTime")
  check("[n] = 'x'", "mixes text or dates with numbers", "Bool")
  check("[t] * 2", "Arithmetic on text")
  check("[t] + [n]", "joins text with a number", "V_String")
  check("IF [t] THEN 1 ELSE 2 ENDIF", "is not True or False")
  check("[d]", "converted to a number")
})

test_that("text in a workflow can never become code", {
  attack <- "x\nstop('run by accident')\r\u2028stop('again') #"
  extra <- paste0(
    "<Properties><Constants><Constant><Namespace>User</Namespace><Name>k</Name><Value>\"); stop('c'); (\"</Value>",
    "</Constant></Constants></Properties>"
  )
  data <- cells(a = c("\"); stop('cell'); (\"", "b"))
  names(data) <- "f`; stop('name'); `"
  path <- workflow_file(list(
    text_input(1, data, name = attack),
    node(2, "formula", formula_config(c("r", "s"), c("1\n// stop('comment')\n+ 1", "'%User.k%'"), c("Double", "V_String")), name = attack),
    node(3, "Bad&#10;stop('plugin')"), node(4, "summarize", summarize_config("r", "Sum&quot;); stop('action'); (&quot;", "x"))
  ), c("1 > 2", "2 > 4"), extra, name = "x")
  for (style in c("tidyverse", "data.table")) {
    script <- suppressWarnings(yxmd_to_r(path, style, unsupported = "passthrough"))
    skip_if_no_styles()
    env <- suppressWarnings(run_script(script))
    expect_equal(env$formula_2$r, c(2, 2))
    expect_equal(env$formula_2$s[1], "\"); stop('c'); (\"")
    expect_equal(env$formula_2[[1]], data[[1]])
  }
})

test_that("a constant between branches of different types is unified", {
  data <- cells(d = c("2024-01-01", NA), t = c("2024-02-02 10:00:00", NA))
  out <- evaluate("IIF(IsNull([d]), [t], [d])", data, "DateTime")
  expect_equal(format(out[1], "%Y-%m-%d"), "2024-01-01")
})

test_that("coverage reports a status for each tool", {
  full <- yxmd_coverage(example())
  expect_s3_class(full, "yxmd_coverage")
  expect_equal(attr(full, "percent"), 100)
  expect_equal(full$status[full$tool == "Browse"], rep("not needed", 2))
  expect_output(print(full), "100% overall: 7 supported")

  part <- yxmd_coverage(read_yxmd(example("needs_work")))
  expect_equal(part$status, c("supported", "partial", "unsupported", "supported", "supported"))
  expect_equal(attr(part, "percent"), 70)
  expect_match(part$detail[2], "DateTimeWorkDays")
  expect_output(print(part), "70% overall")
  expect_output(print(part[, c("tool", "status")]), "partial")

  none <- yxmd_coverage(workflow_file(node(1, "comment")))
  expect_true(is.na(attr(none, "percent")))
  expect_output(print(none), "No tool")
})

test_that("the list of supported tools is complete", {
  tools <- yxmd_supported()
  expect_false(anyNA(tools$notes))
  expect_true(all(c("Join", "Text Input", "Browse") %in% tools$tool))
})
