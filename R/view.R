#' See a workflow next to its R code
#'
#' Draws the workflow as a diagram and writes a web page that shows it beside
#' the R code. Point at a tool to highlight the code that was written for it, or
#' point at the code to highlight the tool. Click a tool to jump to its code.
#' The colour of a tool shows whether it could be converted.
#'
#' The page is one HTML file with no links to other files, so you can send it to
#' someone or keep it with your project.
#'
#' @inheritParams yxmd_to_r
#' @param path Where to save the page. A path that ends in `.svg` saves only the
#'   diagram, as an image. With `NULL`, the default, the page goes to a temporary
#'   file.
#' @param open Whether to open the page in a web browser. By default this happens
#'   only when you work interactively.
#'
#' @return The path of the file, invisibly.
#' @export
#' @examples
#' path <- system.file("extdata", "regional_sales.yxmd", package = "yxmd2r")
#' page <- yxmd_view(path, open = FALSE)
#' file.exists(page)
#'
#' # Only the diagram
#' image <- yxmd_view(path, path = tempfile(fileext = ".svg"), open = FALSE)
yxmd_view <- function(x, style = c("tidyverse", "data.table"), path = NULL,
                      overwrite = FALSE, open = interactive()) {
  style <- match.arg(style)
  check_flag(overwrite, "overwrite")
  check_flag(open, "open")
  if (is.null(path)) {
    path <- tempfile("yxmd_view_", fileext = ".html")
  } else if (!is.character(path) || length(path) != 1L || is.na(path)) {
    stop("`path` must be a single file path, or NULL.", call. = FALSE)
  } else if (file.exists(path) && !overwrite) {
    stop("'", path, "' already exists. Use `overwrite = TRUE` to replace it.", call. = FALSE)
  }
  workflow <- as_workflow(x)
  coverage <- yxmd_coverage(workflow)
  svg <- workflow_svg(workflow, coverage)
  if (grepl("[.]svg$", tolower(path))) {
    text <- svg
  } else {
    # The page shows what is not converted, so the warning is not needed here.
    script <- withCallingHandlers(
      yxmd_to_r(workflow, style = style),
      yxmd_todo_warning = function(w) invokeRestart("muffleWarning")
    )
    text <- view_page(workflow, coverage, svg, script, style)
  }
  con <- file(path, open = "wb")
  writeLines(enc2utf8(text), con, useBytes = TRUE)
  close(con)
  if (open) utils::browseURL(path)
  invisible(path)
}

escape_html <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

# Diagram -------------------------------------------------------------------

box_width <- 132
box_height <- 50

# Uses the positions on the Alteryx canvas, spread out so that boxes with text
# do not overlap. Tools without a position are placed by their order.
layout_tools <- function(nodes) {
  if (anyNA(nodes$x) || anyNA(nodes$y)) {
    nodes$x <- 160 * (seq_len(nrow(nodes)) - 1)
    nodes$y <- 0
    return(nodes)
  }
  n <- nrow(nodes)
  x <- nodes$x - min(nodes$x)
  y <- nodes$y - min(nodes$y)
  if (n > 1L) {
    pairs <- which(upper.tri(diag(n)), arr.ind = TRUE)
    dx <- abs(x[pairs[, 1L]] - x[pairs[, 2L]])
    dy <- abs(y[pairs[, 1L]] - y[pairs[, 2L]])
    # Pairs that are mostly side by side need width, others need height.
    beside <- dx >= dy & dx > 0
    scale_x <- max(1, (box_width + 44) / dx[beside & dy < box_height + 20])
    scale_y <- max(1, (box_height + 24) / dy[!beside & dy > 0 & dx < box_width])
    x <- x * min(scale_x, 6)
    y <- y * min(scale_y, 6)
  }
  nodes$x <- x
  nodes$y <- y
  nodes
}

# Where a connection meets the side of a box, from 0 (top) to 1 (bottom).
anchor_height <- function(anchor) {
  place <- c(
    True = 0.28, False = 0.76, Left = 0.22, Join = 0.5, Right = 0.8,
    Unique = 0.28, Duplicates = 0.76
  )
  at <- unname(place[anchor])
  ifelse(is.na(at), 0.5, at)
}

anchor_label <- function(anchor) {
  label <- unname(c(
    True = "T", False = "F", Left = "L", Join = "J", Right = "R",
    Unique = "U", Duplicates = "D"
  )[anchor])
  ifelse(is.na(label), "", label)
}

diagram_css <- function() {
  paste(
    ".tool rect{stroke-width:1.5}",
    ".tool text{font:600 12px system-ui,-apple-system,'Segoe UI',sans-serif;fill:#1c2733}",
    ".tool .note{font-weight:400;font-size:10.5px;fill:#4d5b68}",
    ".supported rect{fill:#e3f3ec;stroke:#2c8a63}",
    ".partial rect{fill:#fdf1d6;stroke:#b7791f}",
    ".unsupported rect{fill:#fbe4e1;stroke:#c0392b}",
    ".not-needed rect{fill:#eef1f4;stroke:#93a1ae;stroke-dasharray:4 3}",
    ".link{fill:none;stroke:#8493a1;stroke-width:1.6}",
    ".port{font:600 10px system-ui,-apple-system,'Segoe UI',sans-serif;fill:#3f4d5a;stroke:#fff;stroke-width:4;paint-order:stroke}",
    ".group{fill:#f4f6f8;stroke:#ccd4db}",
    ".group-name{font:600 11px system-ui,-apple-system,'Segoe UI',sans-serif;fill:#5c6b79}",
    sep = "\n"
  )
}

fit_text <- function(x, width) {
  ifelse(nchar(x) > width, paste0(trimws(substr(x, 1L, width - 1L)), "\u2026"), x)
}

workflow_svg <- function(workflow, coverage) {
  nodes <- workflow$nodes
  nodes <- nodes[!nodes$tool %in% c("Comment", "Explorer Box"), ]
  is_group <- nodes$tool == "Container"
  groups <- nodes[is_group, ]
  tools <- nodes[!is_group, ]
  if (nrow(tools) == 0L) {
    return(paste0(
      "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 300 60\" width=\"300\" height=\"60\">",
      "<text x=\"20\" y=\"35\">No tools</text></svg>"
    ))
  }
  tools <- layout_tools(tools)
  margin <- 36
  tools$x <- tools$x + margin
  tools$y <- tools$y + margin
  width <- round(max(tools$x) + box_width + margin)
  height <- round(max(tools$y) + box_height + margin)

  group_svg <- vapply(seq_len(nrow(groups)), function(i) {
    inside <- tools[tools$container %in% groups$tool_id[i], ]
    if (nrow(inside) == 0L) return("")
    left <- min(inside$x) - 14
    top <- min(inside$y) - 24
    sprintf(
      paste0(
        "<rect class=\"group\" x=\"%.0f\" y=\"%.0f\" width=\"%.0f\" height=\"%.0f\" rx=\"8\"/>",
        "<text class=\"group-name\" x=\"%.0f\" y=\"%.0f\">%s</text>"
      ),
      left, top, max(inside$x) + box_width + 14 - left, max(inside$y) + box_height + 14 - top,
      left + 10, top + 15, escape_html(fit_text(one_line(groups$annotation[i]), 40L))
    )
  }, "")

  links <- workflow$connections
  links <- links[links$from %in% tools$tool_id & links$to %in% tools$tool_id, ]
  link_svg <- port_svg <- character()
  if (nrow(links) > 0L) {
    a <- match(links$from, tools$tool_id)
    b <- match(links$to, tools$tool_id)
    x1 <- tools$x[a] + box_width
    y1 <- tools$y[a] + box_height * anchor_height(links$from_anchor)
    x2 <- tools$x[b]
    y2 <- tools$y[b] + box_height * anchor_height(links$to_anchor)
    bend <- pmax(24, abs(x2 - x1) / 2)
    link_svg <- sprintf(
      "<path class=\"link\" d=\"M%.0f %.0f C%.0f %.0f %.0f %.0f %.0f %.0f\" marker-end=\"url(#arrow)\"/>",
      x1, y1, x1 + bend, y1, x2 - bend - 6, y2, x2 - 6, y2
    )
    port_svg <- unique(sprintf(
      "<text class=\"port\" x=\"%.0f\" y=\"%.0f\">%s</text>",
      x1 + 14, y1 + 3.5, anchor_label(links$from_anchor)
    )[anchor_label(links$from_anchor) != ""])
  }

  status <- coverage$status[match(tools$tool_id, coverage$tool_id)]
  detail <- coverage$detail[match(tools$tool_id, coverage$tool_id)]
  title <- paste0(tools$tool, ": ", status, ifelse(detail == "", "", paste0(". ", detail)))
  tool_svg <- sprintf(
    paste0(
      "<g class=\"tool %s\" data-tool=\"%s\"><title>%s</title>",
      "<rect x=\"%.0f\" y=\"%.0f\" width=\"%d\" height=\"%d\" rx=\"7\"/>",
      "<text x=\"%.0f\" y=\"%.0f\">%s</text>",
      "<text class=\"note\" x=\"%.0f\" y=\"%.0f\">%s</text></g>"
    ),
    gsub(" ", "-", status), escape_html(tools$tool_id), escape_html(title),
    tools$x, tools$y, box_width, box_height,
    tools$x + 10, tools$y + 21,
    escape_html(fit_text(paste0("[", tools$tool_id, "] ", tools$tool), 18L)),
    tools$x + 10, tools$y + 37, escape_html(fit_text(one_line(tools$annotation), 20L))
  )

  paste(c(
    sprintf(
      paste0(
        "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %d %d\" width=\"%d\" height=\"%d\" ",
        "role=\"img\" aria-label=\"Diagram of the workflow %s\">"
      ),
      width, height, width, height, escape_html(one_line(workflow$name))
    ),
    paste0("<style>\n", diagram_css(), "\n</style>"),
    paste0(
      "<defs><marker id=\"arrow\" viewBox=\"0 0 8 8\" refX=\"6\" refY=\"4\" markerWidth=\"7\" ",
      "markerHeight=\"7\" orient=\"auto\"><path d=\"M0 0L8 4L0 8z\" fill=\"#8493a1\"/></marker></defs>"
    ),
    group_svg[group_svg != ""], link_svg, tool_svg, port_svg, "</svg>"
  ), collapse = "\n")
}

# Page ----------------------------------------------------------------------

# Adds colour classes to R code.
colour_code <- function(lines) {
  out <- escape_html(lines)
  parsed <- tryCatch(
    utils::getParseData(parse(text = lines, keep.source = TRUE)),
    error = function(e) NULL
  )
  if (is.null(parsed)) {
    return(out)
  }
  classes <- c(COMMENT = "c", STR_CONST = "s", SYMBOL_FUNCTION_CALL = "f", NUM_CONST = "n")
  parsed <- parsed[parsed$token %in% names(classes) & parsed$line1 == parsed$line2, ]
  for (i in unique(parsed$line1)) {
    items <- parsed[parsed$line1 == i, ]
    items <- items[order(items$col1), ]
    cut <- function(from, to) escape_html(substr(lines[i], from, to))
    at <- 1L
    line <- ""
    for (k in seq_len(nrow(items))) {
      line <- paste0(
        line, cut(at, items$col1[k] - 1L),
        "<span class=\"", classes[[items$token[k]]], "\">", cut(items$col1[k], items$col2[k]), "</span>"
      )
      at <- items$col2[k] + 1L
    }
    out[i] <- paste0(line, cut(at, nchar(lines[i])))
  }
  out
}

view_page <- function(workflow, coverage, svg, script, style) {
  code <- colour_code(as.character(script))
  steps <- attr(script, "steps")
  first <- if (nrow(steps)) min(steps$first_line) else length(code) + 1L
  blocks <- vapply(seq_len(nrow(steps)), function(i) {
    lines <- code[steps$first_line[i]:steps$last_line[i]]
    paste0(
      "<div class=\"step\" data-tool=\"", escape_html(steps$tool_id[i]), "\"><pre>",
      paste(lines, collapse = "\n"), "</pre></div>"
    )
  }, "")
  setup <- code[seq_len(first - 1L)]
  percent <- attr(coverage, "percent")
  count <- function(s) sum(coverage$status == s)
  template <- readLines(
    system.file("templates", "view.html", package = "yxmd2r", mustWork = TRUE),
    encoding = "UTF-8"
  )
  values <- c(
    NAME = escape_html(one_line(workflow$name)),
    STYLE = style,
    PERCENT = if (is.na(percent)) "No tool needs code" else paste0(format(round(percent, 1)), "% converted"),
    COUNTS = paste0(
      count("supported"), " supported, ", count("partial"), " partial, ",
      count("unsupported"), " unsupported"
    ),
    SVG = svg,
    SETUP = paste(setup, collapse = "\n"),
    STEPS = paste(blocks, collapse = "\n")
  )
  # Each marker is on a line of its own or appears once in a line. Values are
  # placed in one pass, so text from the workflow is never read as a marker.
  parts <- strsplit(paste(template, collapse = "\n"), "@@", fixed = TRUE)[[1L]]
  marks <- seq(2L, length(parts), by = 2L)
  parts[marks] <- values[parts[marks]]
  paste(parts, collapse = "")
}
