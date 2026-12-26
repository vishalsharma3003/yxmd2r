#' See how much of a workflow can be converted
#'
#' Checks every tool in a workflow and says whether [yxmd_to_r()] can convert
#' it. The check does the real conversion behind the scenes, so it looks at the
#' settings and formulas of each tool and not only at its name.
#'
#' @section How the percentage is worked out:
#' A supported tool counts as 1, a partial tool as one half, and an unsupported
#' tool as 0. The total is divided by the number of tools that need code. Tools
#' with the status `"not needed"` do not count.
#'
#' @inheritParams yxmd_to_r
#'
#' @return A data frame of class `yxmd_coverage` with one row per tool and the
#'   columns `tool_id`, `tool`, `annotation`, `status` and `detail`. The status
#'   is one of:
#' \describe{
#'   \item{`"supported"`}{The tool is fully converted.}
#'   \item{`"partial"`}{The tool is converted, but a setting or function in it
#'     is not. `detail` says which.}
#'   \item{`"unsupported"`}{The tool cannot be converted.}
#'   \item{`"not needed"`}{The tool needs no code: a Browse tool, a comment, a
#'     container, a disabled tool, or a tool that gets no data.}
#' }
#' The overall percentage is in `attr(x, "percent")`. It is `NA` when no tool
#' needs code.
#'
#' @seealso [yxmd_supported()] for everything that the package can convert.
#' @export
#' @examples
#' path <- system.file("extdata", "regional_sales.yxmd", package = "yxmd2r")
#' coverage <- yxmd_coverage(path)
#' coverage
#'
#' attr(coverage, "percent")
#'
#' # A workflow with parts that are not supported
#' path <- system.file("extdata", "needs_work.yxmd", package = "yxmd2r")
#' yxmd_coverage(path)
yxmd_coverage <- function(x) {
  workflow <- as_workflow(x)
  result <- convert_workflow(workflow, "tidyverse", "stop", TRUE)
  order <- workflow_order(workflow)$order
  nodes <- workflow$nodes[match(order, workflow$nodes$tool_id), ]
  detail <- vapply(order, function(id) {
    mine <- result$issues[result$issues$tool_id == id, ]
    if (result$status[[id]] != "not needed") mine <- mine[mine$kind != "note", ]
    paste(mine$message, collapse = " ")
  }, "")
  out <- data.frame(
    tool_id = order, tool = nodes$tool, annotation = one_line(nodes$annotation),
    status = unname(result$status[order]), detail = unname(detail),
    stringsAsFactors = FALSE
  )
  counted <- out$status[out$status != "not needed"]
  points <- c(supported = 1, partial = 0.5, unsupported = 0)
  percent <- if (length(counted)) 100 * mean(points[counted]) else NA_real_
  structure(out,
    percent = percent, workflow = workflow$name,
    class = c("yxmd_coverage", "data.frame")
  )
}

#' @export
print.yxmd_coverage <- function(x, ...) {
  percent <- attr(x, "percent")
  if (is.null(percent) || !all(c("tool_id", "tool", "status", "detail") %in% names(x))) {
    # A part of a coverage table is shown as a normal data frame.
    return(NextMethod())
  }
  cat("<Conversion coverage> ", attr(x, "workflow"), "\n", sep = "")
  if (is.na(percent)) {
    cat("No tool in this workflow needs R code.\n")
  } else {
    count <- function(s) sum(x$status == s)
    cat(
      format(round(percent, 1)), "% overall: ", count("supported"), " supported, ",
      count("partial"), " partial, ", count("unsupported"), " unsupported",
      " (", count("not needed"), " not needed)\n",
      sep = ""
    )
  }
  if (nrow(x) > 0L) {
    cat("\n")
    head <- paste0(
      "  [", format(x$tool_id, justify = "right"), "] ", format(x$tool), "  ", x$status
    )
    for (i in seq_len(nrow(x))) {
      cat(head[i], "\n", sep = "")
      if (x$detail[i] != "") cat(strwrap(x$detail[i], width = 76L, prefix = "        "), sep = "\n")
    }
  }
  invisible(x)
}

#' List the tools and functions that can be converted
#'
#' @param what `"tools"` for Alteryx tools, or `"functions"` for the functions
#'   that can be used in Formula and Filter tools.
#'
#' @return A data frame. For tools: `tool` and `notes`. For functions:
#'   `function_name`, `category` and `r_code`, which says what the function
#'   becomes in R. "helper" means that a short function is added to the script.
#' @export
#' @examples
#' yxmd_supported()
#'
#' functions <- yxmd_supported("functions")
#' functions[functions$category == "DateTime", ]
yxmd_supported <- function(what = c("tools", "functions")) {
  what <- match.arg(what)
  if (what == "functions") {
    known <- function_table()
    return(data.frame(
      function_name = names(known),
      category = vapply(known, `[[`, "", "category"),
      r_code = vapply(known, `[[`, "", "r"),
      row.names = NULL, stringsAsFactors = FALSE
    ))
  }
  notes <- c(
    "Text Input" = "All column types.",
    "Input Data" = "CSV and Excel files. Not databases, .yxdb files or wildcards.",
    "Output Data" = "CSV and new Excel files. Not adding to an existing Excel file.",
    "Select" = "Choose, rename, reorder and change types.",
    "Filter" = "Basic and custom filters, with the True and False outputs.",
    "Formula" = "New and changed fields. See yxmd_supported(\"functions\").",
    "Join" = "By fields or by position, with the J, L and R outputs.",
    "Union" = "By name or by position. Not manually arranged columns.",
    "Summarize" = "Group by, and the common number, text and count actions.",
    "Sort" = "Ascending, descending and dictionary order.",
    "Unique" = "The U and D outputs.",
    "Sample" = "All six modes, with or without groups.",
    "Record ID" = "Number and text IDs, in the first or last column.",
    "Browse" = "No code needed.",
    "Comment" = "No code needed.",
    "Container" = "No code needed. The tools inside are converted.",
    "Explorer Box" = "No code needed."
  )
  tools <- c(names(tool_table()), silent_tools())
  data.frame(tool = tools, notes = unname(notes[tools]), stringsAsFactors = FALSE)
}
