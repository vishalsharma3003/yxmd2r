file_config <- function(path, options = "", format = "0", attrs = "") {
  paste0(
    "<File FileFormat=\"", format, "\" ", attrs, ">", xml_escape(path), "</File>",
    "<FormatSpecificOptions>", options, "</FormatSpecificOptions>"
  )
}
as_path <- function(path) gsub("\\", "/", path, fixed = TRUE)
write_text <- function(..., encoding = "UTF-8") {
  path <- tempfile(fileext = ".csv")
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeLines(iconv(enc2utf8(c(...)), "UTF-8", encoding), con, useBytes = TRUE)
  as_path(path)
}
skip_if_no_files <- function() {
  skip_if_not_installed("readr")
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
}

test_that("CSV columns are read as text and converted by later tools", {
  skip_if_no_files()
  path <- write_text("id,name,note", "007,Asha,\"a, b\"", "8,, x ")
  flow <- workflow_file(list(
    node(1, "input", file_config(path)),
    node(2, "formula", formula_config(c("n", "both"), c("ToNumber([id]) + 1", "[id] + [name]"), c("Double", "V_String")))
  ), "1 > 2")
  out <- run_both(flow, "formula_2")
  expect_equal(out$id, c("007", "8"))
  expect_equal(out$name, c("Asha", NA))
  expect_equal(out$note, c("a, b", " x "))
  expect_equal(out$n, c(8, 9))
  expect_equal(out$both, c("007Asha", "8"))
  expect_match(yxmd_to_r(flow), "input_data_1_path <- ", all = FALSE, fixed = TRUE)
})

test_that("CSV options are used", {
  skip_if_no_files()
  path <- write_text("skip me", "1|caf\u00e9", "2|b", "3|c", encoding = "latin1")
  options <- paste0(
    "<HeaderRow>False</HeaderRow><Delimeter>|</Delimeter><ImportLine>2</ImportLine>",
    "<CodePage>28591</CodePage><IgnoreQuotes>DoubleQuotes</IgnoreQuotes>"
  )
  flow <- workflow_file(node(1, "input", file_config(path, options, attrs = "RecordLimit=\"2\"")))
  expect_equal(run_both(flow, "input_data_1"), data.frame(Field_1 = c("1", "2"), Field_2 = c("caf\u00e9", "b")))

  tabbed <- write_text("a\tb", "1\t2")
  flow <- workflow_file(node(1, "input", file_config(tabbed, "<Delimeter>\\t</Delimeter>"), fields = c(a = "V_String:254", b = "V_String:254")))
  expect_equal(run_both(flow, "input_data_1"), data.frame(a = "1", b = "2"))
})

test_that("joins, selects and unions work when columns are not known in advance", {
  skip_if_no_files()
  a <- write_text("id,v", "2,x", "1,y", "5,z")
  b <- write_text("id,v,w", "1,A,B", "2,C,D")
  flow <- workflow_file(list(
    node(1, "input", file_config(a)), node(2, "input", file_config(b)),
    node(3, "join", join_config("id", select = select_config(
      "field=\"Right_id\" selected=\"False\" rename=\"Right_id\" input=\"Right_\"",
      "field=\"Right_w\" selected=\"True\" rename=\"last\" input=\"Right_\"",
      "field=\"*Unknown\" selected=\"True\""
    ))),
    node(4, "union", "<Mode>ByName</Mode>"),
    node(5, "select", select_config(
      "field=\"v\" selected=\"True\" rename=\"value\"", "field=\"*Unknown\" selected=\"True\"", "field=\"id\" selected=\"False\"",
      reorder = "True"
    )),
    node(6, "join", attrs = "joinByRecordPos=\"True\""),
    node(7, "union", "<Mode>ByName</Mode><ByName_OutputMode>Subset</ByName_OutputMode>"),
    node(8, "select", select_config("field=\"v\" selected=\"True\" rename=\"value\"", "field=\"*Unknown\" selected=\"False\"")),
    node(9, "select", select_config("field=\"v\" selected=\"False\"", "field=\"id\" selected=\"True\" rename=\"key\"", "field=\"*Unknown\" selected=\"True\""))
  ), c(
    "1 > 3:Left", "2 > 3:Right", "#1 1 > 4", "#2 2 > 4", "2 > 5", "1 > 6:Left", "2 > 6:Right",
    "#1 1 > 7", "#2 2 > 7", "2 > 8", "2 > 9"
  ))
  joined <- run_both(flow, "join_3")
  expect_equal(joined, data.frame(id = c("1", "2"), v = c("y", "x"), Right_v = c("A", "C"), last = c("B", "D")))
  expect_equal(nrow(run_both(flow, "union_4")), 5)
  expect_equal(run_both(flow, "select_5"), data.frame(value = c("A", "C"), w = c("B", "D")))
  expect_equal(names(run_both(flow, "join_6")), c("id", "v", "Right_id", "Right_v", "w"))
  expect_equal(names(run_both(flow, "union_7")), c("id", "v"))
  expect_equal(run_both(flow, "select_8"), data.frame(value = c("A", "C")))
  expect_equal(run_both(flow, "select_9"), data.frame(key = c("1", "2"), w = c("B", "D")))
})

test_that("CSV files are written as Alteryx writes them", {
  skip_if_no_files()
  data <- cells(n = c("1.5", NA), b = c("True", "False"), d = c("2024-01-05", NA), t = c("2024-01-05 00:00:00", NA))
  types <- c(n = "Double", b = "Bool", d = "Date", t = "DateTime")
  for (style in c("tidyverse", "data.table")) {
    skip_if_no_styles()
    out <- as_path(tempfile(fileext = ".csv"))
    flow <- workflow_file(list(text_input(1, data, types), node(2, "output", file_config(out))), "1 > 2")
    run_script(yxmd_to_r(flow, style))
    expect_equal(readLines(out), c("n,b,d,t", "1.5,True,2024-01-05,2024-01-05 00:00:00", ",False,,"))

    options <- paste0(
      "<HeaderRow>False</HeaderRow><Delimeter>;</Delimeter><LineEndStyle>CRLF</LineEndStyle>",
      "<ForceQuotes>True</ForceQuotes><CodePage>28591</CodePage>"
    )
    flow <- workflow_file(list(text_input(1, cells(a = "x", b = "y")), node(2, "output", file_config(out, options))), "1 > 2")
    script <- yxmd_to_r(flow, style)
    run_script(script)
    expect_equal(readBin(out, "raw", 20), charToRaw("\"x\";\"y\"\r\n"))
    expect_match(script, "written as UTF-8", all = FALSE)
  }
})

test_that("Excel files are read and written", {
  skip_if_no_files()
  out <- as_path(tempfile(fileext = ".xlsx"))
  data <- cells(n = c("1", "2"), t = c("a", NA), d = c("2024-01-05", "2024-02-01"))
  for (style in c("tidyverse", "data.table")) {
    skip_if_no_styles()
    flow <- workflow_file(list(text_input(1, data), node(2, "output", file_config(paste0(out, "|||My Sheet"), "<OutputOption>OverwriteFile</OutputOption>", "25"))), "1 > 2")
    run_script(yxmd_to_r(flow, style))
    expect_equal(readxl::excel_sheets(out), "My Sheet")
  }
  types <- c(n = "Double", t = "V_String:5", d = "Date")
  read <- node(1, "input", file_config(paste0(out, "|||`My Sheet$`"), "", "25"), fields = types)
  expect_equal(
    run_both(workflow_file(read), "input_data_1"),
    data.frame(n = 1:2 + 0, t = c("a", NA), d = as.Date(c("2024-01-05", "2024-02-01")))
  )
  ranged <- node(1, "input", file_config(paste0(out, "|||`My Sheet$A2:B3`"), "<FirstRowData>True</FirstRowData>", "25"))
  expect_equal(run_both(workflow_file(ranged), "input_data_1"), data.frame(Field_1 = 1:2 + 0, Field_2 = c("a", NA)))
  limited <- node(1, "input", file_config(out, "<ImportLine>2</ImportLine><FirstRowData>True</FirstRowData>", "25", "RecordLimit=\"1\""))
  expect_equal(nrow(run_both(workflow_file(limited), "input_data_1")), 1)
})

test_that("adding to an Excel file is reported and never replaces the file", {
  skip_if_no_files()
  out <- tempfile(fileext = ".xlsx")
  writeLines("keep", out)
  flow <- workflow_file(list(text_input(1, cells(a = "1")), node(2, "output", file_config(as_path(out), "<OutputOption>Append</OutputOption>"))), "1 > 2")
  expect_warning(script <- yxmd_to_r(flow), "Adding to an existing Excel file")
  skip_if_no_styles()
  expect_error(run_script(script), "already exists")
  expect_equal(readLines(out), "keep")
})

test_that("file settings that are not supported are reported", {
  read <- function(...) workflow_file(node(1, "input", file_config(...)))
  expect_unsupported <- function(path, message) {
    expect_warning(script <- yxmd_to_r(path), message)
    expect_match(script, "input_data_1 <- ax_todo\\(", all = FALSE)
  }
  expect_unsupported(read("C:\\data\\x.yxdb", format = "19"), "type \"yxdb\"")
  expect_unsupported(read(""), "without a file")
  expect_unsupported(read("C:\\data\\*.csv"), "wildcard")
  expect_unsupported(read("a.xlsx|||<List of Sheet Names>"), "list of sheet names")
  expect_warning(yxmd_to_r(read("a.csv", attrs = "OutputFileName=\"FileName\"")), "file name as a field")
  expect_warning(yxmd_to_r(read("a.csv", "<CodePage>932</CodePage>")), "code page 932")
  expect_warning(yxmd_to_r(read("a.csv", "<IgnoreQuotes>SingleQuotes</IgnoreQuotes>")), "delimiters in quotes")
  expect_warning(yxmd_to_r(read("a.csv", "<Delimeter>\\0</Delimeter>")), "delimiter")

  write <- function(path, extra = "", ...) {
    workflow_file(list(text_input(1, cells(a = "1")), node(2, "output", paste0(file_config(path, ...), extra))), "1 > 2")
  }
  expect_warning(yxmd_to_r(write("x.yxdb", format = "19")), "Only .csv and .xlsx")
  expect_warning(yxmd_to_r(write("")), "without a file")
  expect_warning(yxmd_to_r(write("x.csv", "<MultiFile value=\"True\"/>")), "file name from a field")
})

test_that("Windows paths are written with forward slashes", {
  script <- yxmd_to_r(workflow_file(node(1, "input", file_config("C:\\data\\in 1.csv"))))
  expect_match(script, "input_data_1_path <- \"C:/data/in 1.csv\"", all = FALSE, fixed = TRUE)
})
