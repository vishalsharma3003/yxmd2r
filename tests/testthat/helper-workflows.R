# Builds small workflow files with invented data for the tests.

xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

plugins <- c(
  text = "AlteryxBasePluginsGui.TextInput.TextInput",
  input = "AlteryxBasePluginsGui.DbFileInput.DbFileInput",
  output = "AlteryxBasePluginsGui.DbFileOutput.DbFileOutput",
  select = "AlteryxBasePluginsGui.AlteryxSelect.AlteryxSelect",
  filter = "AlteryxBasePluginsGui.Filter.Filter",
  formula = "AlteryxBasePluginsGui.Formula.Formula",
  join = "AlteryxBasePluginsGui.Join.Join",
  union = "AlteryxBasePluginsGui.Union.Union",
  summarize = "AlteryxSpatialPluginsGui.Summarize.Summarize",
  sort = "AlteryxBasePluginsGui.Sort.Sort",
  unique = "AlteryxBasePluginsGui.Unique.Unique",
  sample = "AlteryxBasePluginsGui.Sample.Sample",
  record = "AlteryxBasePluginsGui.RecordID.RecordID",
  browse = "AlteryxBasePluginsGui.BrowseV2.BrowseV2",
  comment = "AlteryxGuiToolkit.TextBox.TextBox",
  container = "AlteryxGuiToolkit.ToolContainer.ToolContainer",
  multirow = "AlteryxBasePluginsGui.MultiRowFormula.MultiRowFormula"
)

# `fields` is a named character vector of Alteryx types, optionally "Type:size".
node <- function(id, tool, config = "", name = "", fields = NULL, children = NULL,
                 attrs = "", x = 100 * id, y = 50) {
  meta <- ""
  if (!is.null(fields)) {
    parts <- strsplit(fields, ":", fixed = TRUE)
    meta <- paste0(
      "<MetaInfo connection=\"Output\"><RecordInfo>",
      paste0(
        "<Field name=\"", xml_escape(names(fields)), "\" type=\"",
        vapply(parts, `[`, "", 1), "\" size=\"",
        vapply(parts, function(p) if (length(p) > 1) p[2] else "", ""), "\"/>",
        collapse = ""
      ),
      "</RecordInfo></MetaInfo>"
    )
  }
  plugin <- if (tool %in% names(plugins)) plugins[[tool]] else tool
  paste0(
    "<Node ToolID=\"", id, "\"><GuiSettings Plugin=\"", plugin, "\"><Position x=\"", x,
    "\" y=\"", y, "\"/></GuiSettings><Properties><Configuration ", attrs, ">", config,
    "</Configuration><Annotation><Name>", xml_escape(name), "</Name></Annotation>", meta,
    "</Properties>",
    if (!is.null(children)) paste0("<ChildNodes>", paste(children, collapse = ""), "</ChildNodes>"),
    "</Node>"
  )
}

# "1 > 2" connects Output to Input, "3:True > 5:Left" names the anchors, and
# "#2 1 > 4" names the connection.
link <- function(text) {
  name <- if (startsWith(text, "#")) sub(" .*", "", text) else ""
  ends <- strsplit(trimws(sub("^#[0-9]+ ", "", text)), " > ", fixed = TRUE)[[1]]
  side <- strsplit(ends, ":", fixed = TRUE)
  paste0(
    "<Connection name=\"", name, "\"><Origin ToolID=\"", side[[1]][1], "\" Connection=\"",
    if (length(side[[1]]) > 1) side[[1]][2] else "Output",
    "\"/><Destination ToolID=\"", side[[2]][1], "\" Connection=\"",
    if (length(side[[2]]) > 1) side[[2]][2] else "Input", "\"/></Connection>"
  )
}

workflow_file <- function(nodes, links = character(), extra = "", name = "test") {
  dir <- tempfile("wf")
  dir.create(dir)
  path <- file.path(dir, paste0(name, ".yxmd"))
  text <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?><AlteryxDocument yxmdVer=\"2023.1\"><Nodes>",
    paste(nodes, collapse = ""), "</Nodes><Connections>",
    paste(vapply(links, link, ""), collapse = ""), "</Connections>", extra, "</AlteryxDocument>"
  )
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(text), con, useBytes = TRUE)
  path
}

# A Text Input tool from a data frame of text. NA gives an empty cell.
text_input <- function(id, data, fields = NULL, ...) {
  data[] <- lapply(data, as.character)
  rows <- vapply(seq_len(nrow(data)), function(i) {
    cells <- vapply(data, `[[`, "", i)
    paste0("<r>", paste0(
      ifelse(is.na(cells), "<c/>", paste0("<c>", xml_escape(cells), "</c>")), collapse = ""
    ), "</r>")
  }, "")
  config <- paste0(
    "<NumRows value=\"", nrow(data), "\"/><Fields>",
    paste0("<Field name=\"", xml_escape(names(data)), "\"/>", collapse = ""),
    "</Fields><Data>", paste(rows, collapse = ""), "</Data>"
  )
  node(id, "text", config, fields = fields, ...)
}

cells <- function(...) data.frame(..., check.names = FALSE, stringsAsFactors = FALSE)

formula_config <- function(field, expression, type = "Double", size = "", enabled = "True") {
  paste0("<FormulaFields>", paste0(
    "<FormulaField expression=\"", gsub("\n", "&#10;", xml_escape(expression)), "\" field=\"",
    xml_escape(field), "\" type=\"", type, "\" size=\"", size, "\" enabled=\"", enabled, "\"/>",
    collapse = ""
  ), "</FormulaFields>")
}

filter_config <- function(expression) {
  paste0("<Expression>", xml_escape(expression), "</Expression><Mode>Custom</Mode>")
}

run_script <- function(script) {
  env <- new.env(parent = globalenv())
  suppressPackageStartupMessages(eval(parse(text = script, encoding = "UTF-8"), env))
  env
}

plain <- function(x) {
  x <- as.data.frame(x)
  attributes(x) <- attributes(x)[c("names", "class", "row.names")]
  class(x) <- "data.frame"
  rownames(x) <- NULL
  x[] <- lapply(x, function(column) if (is.integer(column)) as.numeric(column) else column)
  x
}

skip_if_no_styles <- function() {
  skip_if_not_installed("dplyr", "1.1.1")
  skip_if_not_installed("data.table", "1.16.0")
}

# Converts and runs a workflow in both styles, checks that both give the same
# table, and returns it.
run_both <- function(path, var, ...) {
  skip_if_no_styles()
  results <- lapply(c("tidyverse", "data.table"), function(style) {
    plain(run_script(yxmd_to_r(path, style, ...))[[var]])
  })
  expect_equal(results[[1]], results[[2]], info = "tidyverse and data.table results")
  results[[1]]
}

# Works out one expression for a table, in both styles.
evaluate <- function(expression, data = cells(row = "1"), type = "Double", size = "", fields = NULL) {
  path <- workflow_file(
    list(text_input(1, data, fields), node(2, "formula", formula_config("result", expression, type, size))),
    "1 > 2"
  )
  run_both(path, "formula_2")$result
}

select_config <- function(..., reorder = "False") {
  rows <- c(...)
  paste0(
    "<OrderChanged value=\"", reorder, "\"/><SelectFields>",
    paste0("<SelectField ", rows, "/>", collapse = ""), "</SelectFields>"
  )
}

join_config <- function(left, right = left, select = "") {
  keys <- function(side, names) {
    paste0("<JoinInfo connection=\"", side, "\">", paste0("<Field field=\"", names, "\"/>", collapse = ""), "</JoinInfo>")
  }
  paste0(
    keys("Left", left), keys("Right", right),
    if (nzchar(select)) paste0("<SelectConfiguration><Configuration outputConnection=\"Join\">", select, "</Configuration></SelectConfiguration>")
  )
}

summarize_config <- function(field, action, rename = paste0(action, "_", field), inner = "") {
  paste0("<SummarizeFields>", paste0(
    "<SummarizeField field=\"", field, "\" action=\"", action, "\" rename=\"", rename, "\">", inner,
    "</SummarizeField>", collapse = ""
  ), "</SummarizeFields>")
}
