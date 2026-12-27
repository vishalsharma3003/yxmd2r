test_that("tools, connections and settings are read", {
  path <- system.file("extdata", "regional_sales.yxmd", package = "yxmd2r")
  workflow <- read_yxmd(path)
  expect_s3_class(workflow, "yxmd_workflow")
  expect_equal(workflow$name, "regional_sales")
  expect_equal(workflow$version, "2023.1")
  expect_equal(nrow(workflow$nodes), 10)
  expect_equal(workflow$nodes$tool[1:4], c("Text Input", "Text Input", "Filter", "Formula"))
  expect_equal(workflow$nodes$annotation[3], "Orders with units")
  expect_equal(workflow$connections$from_anchor[2], "True")
  expect_equal(workflow$connections$to_anchor[3], "Left")
  expect_named(workflow$config, workflow$nodes$tool_id)
})

test_that("print and summary describe the workflow", {
  path <- system.file("extdata", "regional_sales.yxmd", package = "yxmd2r")
  workflow <- read_yxmd(path)
  expect_output(print(workflow), "10 tools \\(0 disabled\\), 8 connections")
  overview <- summary(workflow)
  expect_equal(overview$starts, c("1", "2"))
  expect_equal(overview$ends, "7")
  expect_equal(sum(overview$tools$count), 10)
  expect_output(print(overview), "Last tools \\(by ID\\): 7")

  many <- read_yxmd(workflow_file(lapply(1:25, node, tool = "comment")))
  expect_output(print(many), "and 5 more")
})

test_that("containers pass their disabled setting to the tools inside", {
  inner <- node(3, "container", "<Disabled value=\"False\"/>", children = text_input(4, cells(a = 1)))
  outer <- node(2, "container", "<Disabled value=\"True\"/>", children = inner)
  workflow <- read_yxmd(workflow_file(list(text_input(1, cells(a = 1)), outer)))
  expect_equal(workflow$nodes$disabled, c(FALSE, TRUE, TRUE, TRUE))
  expect_equal(workflow$nodes$container, c(NA, NA, "2", "3"))
  expect_output(print(workflow), "disabled")
})

test_that("macros and unknown tools get a readable name", {
  macro <- paste0(
    "<Node ToolID=\"1\"><GuiSettings><Position x=\"1\" y=\"1\"/></GuiSettings><Properties/>",
    "<EngineSettings Macro=\"tools\\Clean.yxmc\"/></Node>"
  )
  bare <- "<Node ToolID=\"3\"/>"
  workflow <- read_yxmd(workflow_file(list(macro, node(2, "multirow"), bare)))
  expect_equal(workflow$nodes$tool, c("Macro Clean.yxmc", "Multi Row Formula", "Unknown tool"))
})

test_that("user constants are read", {
  extra <- paste0(
    "<Properties><Constants>",
    "<Constant><Namespace>User</Namespace><Name>Rate</Name><Value>1.2</Value></Constant>",
    "<Constant><Namespace>Engine</Namespace><Name>Version</Name><Value>9</Value></Constant>",
    "</Constants></Properties>"
  )
  expect_equal(read_yxmd(workflow_file(list(), extra = extra))$constants, c(Rate = "1.2"))
})

test_that("bad files give clear errors", {
  bad <- function(text) {
    path <- tempfile(fileext = ".yxmd")
    writeLines(text, path)
    path
  }
  expect_error(read_yxmd(1), "single file path")
  expect_error(read_yxmd("no-such-file.yxmd"), "File not found")
  expect_error(read_yxmd(bad("<AlteryxDocument><Nodes>")), "as XML")
  expect_error(read_yxmd(bad("not xml at all")), "as XML")
  expect_error(read_yxmd(bad("")), "as XML")
  expect_error(read_yxmd(bad("<html/>")), "not an Alteryx workflow")
  expect_error(read_yxmd(bad("<AlteryxDocument><Nodes><Node/></Nodes></AlteryxDocument>")), "no ToolID")
  expect_error(read_yxmd(workflow_file(list(node(1, "sort"), node(1, "sort")))), "more than once")
  expect_error(read_yxmd(workflow_file(list(node(1, "sort")), "1 > 9")), "ToolID 9")
  broken <- "<AlteryxDocument><Connections><Connection/></Connections></AlteryxDocument>"
  expect_error(read_yxmd(bad(broken)), "no origin")
})

test_that("external entities in the XML are not read", {
  secret <- tempfile()
  writeLines("do not read me", secret)
  # A Windows path needs forward slashes and a leading slash to be a valid URI.
  uri <- paste0("file:///", sub("^/", "", normalizePath(secret, winslash = "/")))
  path <- tempfile(fileext = ".yxmd")
  writeLines(paste0(
    "<!DOCTYPE AlteryxDocument [<!ENTITY x SYSTEM \"", uri, "\">]>",
    "<AlteryxDocument><Nodes>", node(1, "text", name = "NAME"), "</Nodes></AlteryxDocument>"
  ), path)
  text <- sub("NAME", "&x;", readLines(path), fixed = TRUE)
  writeLines(text, path)
  expect_no_match(read_yxmd(path)$nodes$annotation, "do not read me")
})
