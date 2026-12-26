read_page <- function(...) paste(readLines(yxmd_view(..., open = FALSE), encoding = "UTF-8"), collapse = "\n")

test_that("the page shows each tool and its code", {
  path <- system.file("extdata", "regional_sales.yxmd", package = "yxmd2r")
  page <- read_page(path)
  expect_match(page, "100% converted: 7 supported", fixed = TRUE)
  expect_match(page, "<div class=\"step\" data-tool=\"6\">", fixed = TRUE)
  expect_match(page, "<g class=\"tool supported\" data-tool=\"6\">", fixed = TRUE)
  expect_match(page, "<g class=\"tool not-needed\" data-tool=\"8\">", fixed = TRUE)
  expect_no_match(page, "@@", fixed = TRUE)
  expect_no_match(page, "(src|href)=")
  expect_match(read_page(path, style = "data.table"), "R code (data.table)", fixed = TRUE)
})

test_that("the diagram can be saved as a valid image", {
  file <- tempfile(fileext = ".svg")
  path <- system.file("extdata", "needs_work.yxmd", package = "yxmd2r")
  expect_invisible(yxmd_view(path, path = file, open = FALSE))
  svg <- xml2::read_xml(file)
  expect_equal(xml2::xml_name(svg), "svg")
  expect_length(xml2::xml_find_all(svg, "//*[@data-tool]"), 5)
  expect_error(yxmd_view(path, path = file, open = FALSE), "already exists")
  expect_no_error(yxmd_view(path, path = file, overwrite = TRUE, open = FALSE))
  expect_error(yxmd_view(path, path = NA, open = FALSE), "single file path")
})

test_that("text from the workflow is escaped", {
  bad <- "<script>alert(1)</script> @@SVG@@ \"&"
  path <- workflow_file(list(
    text_input(1, cells(a = "</pre><script>1</script> \u65e5"), name = bad),
    node(2, "filter", filter_config("[a] = '</pre>'"), name = bad)
  ), "1 > 2")
  page <- read_page(path)
  expect_no_match(page, "<script>alert", fixed = TRUE)
  expect_no_match(page, "<script>1", fixed = TRUE)
  expect_equal(lengths(regmatches(page, gregexpr("<svg ", page, fixed = TRUE))), 1)
  expect_match(page, "\u65e5")
})

test_that("containers, missing positions and empty workflows are drawn", {
  inner <- list(text_input(2, cells(a = "1"), x = 100, y = 100), node(3, "record", x = 100, y = 160))
  boxed <- workflow_file(list(node(1, "container", name = "Group one", children = inner), node(5, "container")), "2 > 3")
  expect_match(read_page(boxed), "Group one")
  bare <- "<Node ToolID=\"1\"><GuiSettings Plugin=\"x.Sort\"/></Node>"
  expect_match(read_page(workflow_file(bare)), "data-tool=\"1\"")
  expect_match(read_page(workflow_file(node(1, "comment"))), "No tools")
})
