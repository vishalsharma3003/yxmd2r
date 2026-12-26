#' Convert an Alteryx workflow to an R script
#'
#' Writes an R script that does the same work as the workflow. The script is
#' plain, commented R code. It has one step per Alteryx tool, in the order in
#' which the data flows, and it does not need this package to run.
#'
#' @section What the script needs:
#' Scripts in the tidyverse style use \pkg{dplyr}. They also use \pkg{readr} for
#' CSV files. Scripts in the data.table style use \pkg{data.table}. Both use
#' \pkg{readxl} and \pkg{writexl} for Excel files. You need R 4.1, dplyr 1.1.1
#' or data.table 1.16.0, or later versions.
#'
#' @section Steps that cannot be converted:
#' A tool, function or setting that is not supported is never left out
#' silently. You get:
#'
#' * a `# TODO` comment at that step in the script,
#' * one warning (of class `yxmd_todo_warning`) that lists all of them, and
#' * a call to `ax_todo()` in the code when there is no result to continue with.
#'
#' With `unsupported = "stop"`, `ax_todo()` stops the script, so an unfinished
#' script can never give a wrong result. With `unsupported = "passthrough"`, the
#' script goes on: an unsupported tool passes on its input unchanged and an
#' unsupported function gives `NA`, each with a warning when the script runs.
#'
#' @section Assumptions:
#' Alteryx and R differ in how they treat nulls, sorting, rounding and text
#' positions. The top of each script lists the assumptions that apply to it.
#' `vignette("supported-tools", package = "yxmd2r")` explains all of them.
#'
#' @param x A workflow from [read_yxmd()], or the path to a `.yxmd` file.
#' @param style The kind of R code to write: `"tidyverse"` (the default) or
#'   `"data.table"`. Both give the same results.
#' @param path Where to save the script, such as `"sales.R"`. With `NULL`, the
#'   default, no file is written.
#' @param overwrite Whether an existing file at `path` may be replaced.
#' @param unsupported What the script does at a step that could not be
#'   converted: `"stop"` (the default) or `"passthrough"`. See below.
#' @param match_order Some Alteryx tools (Join, Unique and Summarize) also sort
#'   their output. With `TRUE`, the default, the script sorts in the same way.
#'   With `FALSE`, it leaves this out, which gives shorter code.
#'
#' @return The script, as an object of class `yxmd_script`: a character vector
#'   with one element per line. Printing it shows the code. It has these
#'   attributes:
#' \describe{
#'   \item{`issues`}{A data frame of everything to check: `tool_id`, `tool`,
#'     `kind` (`"unsupported"`, `"todo"` or `"note"`) and `message`.}
#'   \item{`steps`}{A data frame that shows which lines belong to which tool:
#'     `tool_id`, `first_line` and `last_line`.}
#' }
#' The script is returned invisibly when it is saved to `path`.
#'
#' @seealso [yxmd_coverage()] to check a workflow before you convert it,
#'   [yxmd_compare()] to check the result afterwards, and [yxmd_view()] to see
#'   the workflow and the code side by side.
#' @export
#' @examples
#' path <- system.file("extdata", "regional_sales.yxmd", package = "yxmd2r")
#'
#' # Show the R code
#' yxmd_to_r(path)
#'
#' # The same workflow with data.table, saved to a file
#' file <- tempfile(fileext = ".R")
#' yxmd_to_r(path, style = "data.table", path = file)
#' head(readLines(file))
#'
#' # Which lines were written for which tool?
#' script <- yxmd_to_r(path)
#' attr(script, "steps")
yxmd_to_r <- function(x, style = c("tidyverse", "data.table"), path = NULL,
                      overwrite = FALSE, unsupported = c("stop", "passthrough"),
                      match_order = TRUE) {
  style <- match.arg(style)
  unsupported <- match.arg(unsupported)
  check_flag(overwrite, "overwrite")
  check_flag(match_order, "match_order")
  if (!is.null(path)) {
    if (!is.character(path) || length(path) != 1L || is.na(path)) {
      stop("`path` must be a single file path, or NULL.", call. = FALSE)
    }
    if (file.exists(path) && !overwrite) {
      stop("'", path, "' already exists. Use `overwrite = TRUE` to replace it.", call. = FALSE)
    }
  }
  workflow <- as_workflow(x)
  result <- convert_workflow(workflow, style, unsupported, match_order)
  script <- write_script(result, workflow, style, unsupported)
  warn_todos(attr(script, "issues"))

  if (is.null(path)) {
    return(script)
  }
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(unclass(script)), con, useBytes = TRUE)
  invisible(script)
}

#' @export
print.yxmd_script <- function(x, ...) {
  cat(x, sep = "\n")
  invisible(x)
}

check_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    stop("`", name, "` must be TRUE or FALSE.", call. = FALSE)
  }
}

as_workflow <- function(x) {
  if (inherits(x, "yxmd_workflow")) x else read_yxmd(x)
}

warn_todos <- function(issues) {
  issues <- issues[issues$kind != "note", , drop = FALSE]
  if (nrow(issues) == 0L) {
    return(invisible())
  }
  lines <- paste0("* Tool ", issues$tool_id, " (", issues$tool, "): ", issues$message)
  shown <- utils::head(lines, 10L)
  if (length(lines) > 10L) {
    shown <- c(shown, paste0("* ... and ", length(lines) - 10L, " more, see attr(script, \"issues\")"))
  }
  text <- paste0(
    "Parts of the workflow need your attention. Look for TODO in the script.\n",
    paste(shown, collapse = "\n")
  )
  warning(structure(
    class = c("yxmd_todo_warning", "warning", "condition"),
    list(message = text, call = NULL, issues = issues)
  ))
}

# Conversion ----------------------------------------------------------------

variable_name <- function(tool, id) {
  base <- gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(tool)))
  if (!grepl("^[a-z]", base)) base <- "tool"
  paste0(base, "_", gsub("[^A-Za-z0-9]+", "_", id))
}

convert_workflow <- function(workflow, style, unsupported, match_order) {
  ctx <- new_context(workflow, style, match_order)
  nodes <- workflow$nodes
  links <- workflow$connections
  known <- tool_table()
  plan <- workflow_order(workflow)
  outputs <- list()
  steps <- list()
  status <- stats::setNames(rep("not needed", nrow(nodes)), nodes$tool_id)
  add_step <- function(id, code) {
    steps[[length(steps) + 1L]] <<- list(tool_id = id, code = code)
  }

  for (id in plan$order) {
    node <- nodes[nodes$tool_id == id, ]
    if (node$tool %in% silent_tools()) next
    ctx$tool_id <- id
    if (node$disabled) {
      ctx$note("Skipped, because it is disabled in Alteryx.")
      add_step(id, NULL)
      next
    }
    incoming <- links[links$to == id, , drop = FALSE]
    used_anchors <- unique(links$from_anchor[links$from == id])
    entry <- known[[node$tool]]

    if (id %in% plan$cycle) {
      ctx$unsupported("The tool is part of, or follows, a loop of connections.")
      status[[id]] <- "unsupported"
      add_step(id, NULL)
      next
    }
    # Connections named #1, #2, ... set the order of the inputs.
    number <- suppressWarnings(as.numeric(sub("^#", "", incoming$name)))
    incoming <- incoming[order(number, incoming$name), , drop = FALSE]
    source <- paste(incoming$from, incoming$from_anchor)
    ready <- source %in% names(outputs)
    needs <- if (is.null(entry)) character() else entry$inputs
    inputs <- find_inputs(needs, incoming, source, outputs)
    if (is.null(inputs) || (is.null(entry) && nrow(incoming) > 0L && !any(ready))) {
      ctx$note(
        "Skipped, because it gets no data",
        if (nrow(incoming) > 0L) ": the tool before it was skipped" else ": nothing is connected to it", "."
      )
      add_step(id, NULL)
      next
    }
    if (identical(needs, "Input") && sum(ready) > 1L) {
      ctx$todo("Only the first of ", sum(ready), " connections into this tool is used.")
    }
    if (identical(needs, "many") && !all(ready)) {
      ctx$note("An input that comes from a skipped tool is left out.")
    }

    tool <- list(
      id = id, name = node$tool, var = variable_name(node$tool, id),
      config = workflow$config[[id]], fields = workflow$fields[[id]],
      uses = function(anchor) {
        length(used_anchors) == 0L || anchor %in% used_anchors
      }
    )
    if (is.na(tool$config)) tool$config <- xml2::read_xml("<Configuration/>")
    ctx$schema <- if (length(inputs)) inputs[[1L]]$schema else new_schema()

    result <- NULL
    if (is.null(entry)) {
      ctx$unsupported("The ", node$tool, " tool (", node$plugin, ") is not supported.")
    } else {
      result <- entry$convert(tool, ctx, inputs)
    }
    status[[id]] <- tool_status(ctx$issues, id)
    if (is.null(result)) {
      first <- if (any(ready)) outputs[[source[ready][1L]]]
      result <- placeholder(tool, ctx, first, used_anchors, unsupported)
    }
    for (anchor in names(result$outputs)) {
      outputs[[paste(id, anchor)]] <- result$outputs[[anchor]]
    }
    add_step(id, result$code)
  }

  issues <- ctx$issues
  issues$tool <- nodes$tool[match(issues$tool_id, nodes$tool_id)]
  list(
    steps = steps, status = status, assumptions = ctx$assumptions, files = ctx$files,
    issues = issues[, c("tool_id", "tool", "kind", "message")]
  )
}

# The tables that go into a tool, or NULL when a required one is missing.
find_inputs <- function(needs, incoming, source, outputs) {
  if (length(needs) == 0L) {
    return(list())
  }
  ready <- source %in% names(outputs)
  if (length(needs) == 1L) {
    if (!any(ready)) return(NULL)
    use <- if (needs == "many") ready else which(ready)[1L]
    return(unname(outputs[source[use]]))
  }
  at <- match(needs, ifelse(ready, incoming$to_anchor, NA))
  if (anyNA(at)) {
    return(NULL)
  }
  stats::setNames(outputs[source[at]], needs)
}

tool_status <- function(issues, id) {
  kinds <- issues$kind[issues$tool_id == id]
  if ("unsupported" %in% kinds) {
    "unsupported"
  } else if ("todo" %in% kinds) {
    "partial"
  } else {
    "supported"
  }
}

# Code for a tool that cannot be converted.
placeholder <- function(tool, ctx, input, anchors, unsupported) {
  if (length(anchors) == 0L) anchors <- "Output"
  what <- r_string(paste0("tool ", tool$id, " (", one_line(tool$name), ")"))
  vars <- tool$var
  if (length(anchors) > 1L) {
    vars <- vapply(anchors, function(a) variable_name(tool$var, a), "")
  }
  schema <- new_schema(complete = FALSE)
  if (unsupported == "stop") {
    code <- paste0(vars, " <- ax_todo(", what, ")")
  } else {
    code <- c(
      paste0("ax_todo(", what, ")"),
      paste(vars, "<-", if (is.null(input)) "data.frame()" else input$var)
    )
    if (is.null(input) && ctx$style == "data.table") code <- sub("data.frame()", "data.table()", code, fixed = TRUE)
    if (!is.null(input)) schema <- input$schema
  }
  outputs <- lapply(vars, output, schema = schema)
  names(outputs) <- anchors
  list(code = code, outputs = outputs)
}

# Script --------------------------------------------------------------------

section <- function(title) {
  paste("#", title, strrep("-", max(4L, 74L - nchar(title))))
}

split_lines <- function(code) {
  if (length(code) == 0L) character() else unlist(strsplit(code, "\n", fixed = TRUE))
}

comment_lines <- function(label, text) {
  unlist(lapply(text, function(t) {
    lines <- strwrap(t, width = 76L - nchar(label))
    paste0("# ", c(label, rep(strrep(" ", nchar(label)), length(lines) - 1L)), lines)
  }))
}

write_script <- function(result, workflow, style, unsupported) {
  nodes <- workflow$nodes
  body <- character()
  marks <- list()
  for (step in result$steps) {
    node <- nodes[nodes$tool_id == step$tool_id, ]
    title <- paste0("[", one_line(node$tool_id), "] ", one_line(node$tool))
    if (node$annotation != "") title <- paste0(title, ": ", shorten(one_line(node$annotation), 60L))
    mine <- result$issues[result$issues$tool_id == step$tool_id, ]
    lines <- c(
      section(title),
      comment_lines("TODO: ", mine$message[mine$kind != "note"]),
      comment_lines("NOTE: ", mine$message[mine$kind == "note"]),
      split_lines(step$code)
    )
    marks[[length(marks) + 1L]] <- data.frame(
      tool_id = step$tool_id, first_line = length(body) + 1L,
      last_line = length(body) + length(lines), stringsAsFactors = FALSE
    )
    body <- c(body, lines, "")
  }
  if (length(body) == 0L) {
    body <- c("# The workflow has no tools that produce R code.", "")
  }

  used <- helpers_used(body)
  helpers <- unlist(lapply(helper_library()[used], c, ""), use.names = FALSE)
  if (any(grepl("ax_todo(", body, fixed = TRUE))) {
    helpers <- c(todo_helper(unsupported), "", helpers)
  }
  assumptions <- assumption_table()
  assumptions <- assumptions[names(assumptions) %in% result$assumptions]
  problems <- sum(result$issues$kind != "note")

  head <- c(
    paste("# R version of the Alteryx workflow", shorten(one_line(workflow$name), 60L)),
    paste0("# Written by the R package yxmd2r ", utils::packageVersion("yxmd2r"), " in ", style, " style"),
    if (problems > 0L) {
      paste0("# Not finished: ", problems, " item", if (problems > 1L) "s", " to complete. Search for TODO.")
    },
    if (length(assumptions)) c(
      "#", "# How Alteryx behaviour is carried over:", comment_lines("- ", assumptions)
    ),
    "",
    if (style == "tidyverse") "library(dplyr, warn.conflicts = FALSE)" else "library(data.table)",
    "",
    if (length(result$files)) c(
      section("Files"),
      "# Change these paths if the files are somewhere else.",
      paste(names(result$files), "<-", r_string(result$files)), ""
    ),
    if (length(helpers)) c(
      section("Helper functions"),
      "# These reproduce Alteryx behaviour that differs from R.", "", helpers
    )
  )
  script <- c(head, body)
  script <- script[seq_len(max(which(script != "")))]

  marks <- do.call(rbind, marks)
  if (is.null(marks)) {
    marks <- data.frame(tool_id = character(), first_line = integer(), last_line = integer())
  }
  marks$first_line <- marks$first_line + length(head)
  marks$last_line <- marks$last_line + length(head)
  rownames(marks) <- NULL
  issues <- result$issues
  rownames(issues) <- NULL
  structure(script, class = "yxmd_script", issues = issues, steps = marks)
}
