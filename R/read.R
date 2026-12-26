#' Read an Alteryx workflow file
#'
#' Parses the XML of an Alteryx Designer workflow (`.yxmd`) into an R object
#' that lists its tools, the connections between them, and the settings of each
#' tool. The file is only read. Nothing in the workflow is ever run.
#'
#' @param path Path to a `.yxmd` file. Macros (`.yxmc`) and analytic apps
#'   (`.yxwz`) share the same XML layout and can be read too, but their
#'   interface tools are reported as unsupported.
#'
#' @return An object of class `yxmd_workflow`, which is a list with:
#' \describe{
#'   \item{name}{The file name without its extension.}
#'   \item{path}{The path that was read.}
#'   \item{version}{The `yxmdVer` value stored in the file, or `NA`.}
#'   \item{nodes}{A data frame with one row per tool: `tool_id`, `tool` (a short
#'     name such as `"Filter"`), `plugin` (the full Alteryx name), `annotation`,
#'     `x` and `y` (canvas position), `container` (the ID of the enclosing
#'     container, or `NA`) and `disabled`.}
#'   \item{connections}{A data frame with one row per connection: `from`,
#'     `from_anchor`, `to`, `to_anchor` and `name`.}
#'   \item{config}{A list of `<Configuration>` XML nodes, named by tool ID.}
#'   \item{fields}{A list, named by tool ID, of the field names and types that
#'     Alteryx saved for the tool. Often empty.}
#'   \item{constants}{A named character vector of user constants.}
#' }
#'
#' `print()` shows a short overview, and `summary()` counts the tools by type
#' and lists where data enters and leaves the workflow.
#'
#' @seealso [yxmd_to_r()] to convert the workflow, [yxmd_coverage()] to see how
#'   much of it can be converted.
#' @export
#' @examples
#' path <- system.file("extdata", "regional_sales.yxmd", package = "yxmd2r")
#' workflow <- read_yxmd(path)
#' workflow
#'
#' # One row per tool
#' workflow$nodes[, c("tool_id", "tool", "annotation")]
#'
#' summary(workflow)
read_yxmd <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    stop("`path` must be a single file path.", call. = FALSE)
  }
  if (!file.exists(path) || dir.exists(path)) {
    stop("File not found: ", path, call. = FALSE)
  }

  # NONET stops the XML parser from fetching anything from the network, and
  # entities are not expanded because NOENT is not set.
  doc <- tryCatch(
    xml2::read_xml(path, options = "NONET"),
    error = function(e) {
      stop(
        "Could not read '", basename(path), "' as XML: ",
        trimws(conditionMessage(e)),
        call. = FALSE
      )
    }
  )
  if (!identical(xml2::xml_name(doc), "AlteryxDocument")) {
    stop(
      "'", basename(path), "' is not an Alteryx workflow: the top-level ",
      "element is <", xml2::xml_name(doc), ">, not <AlteryxDocument>.",
      call. = FALSE
    )
  }

  xml_nodes <- xml2::xml_find_all(doc, "/AlteryxDocument/Nodes//Node")
  ids <- xml2::xml_attr(xml_nodes, "ToolID")
  if (anyNA(ids)) {
    stop("A <Node> in the workflow has no ToolID.", call. = FALSE)
  }
  if (anyDuplicated(ids)) {
    stop(
      "The workflow uses ToolID ", ids[anyDuplicated(ids)],
      " more than once.",
      call. = FALSE
    )
  }

  nodes <- read_nodes(xml_nodes, ids)
  connections <- read_connections(doc)
  lost <- setdiff(c(connections$from, connections$to), ids)
  if (length(lost) > 0L) {
    stop(
      "A connection refers to a tool that is not in the workflow: ToolID ",
      paste(lost, collapse = ", "), ".",
      call. = FALSE
    )
  }

  config <- lapply(xml_nodes, function(node) {
    xml2::xml_find_first(node, "./Properties/Configuration")
  })
  fields <- lapply(xml_nodes, read_fields)
  names(config) <- names(fields) <- ids

  structure(
    list(
      name = sub("\\.[^.]*$", "", basename(path)),
      path = path,
      version = xml2::xml_attr(doc, "yxmdVer"),
      nodes = nodes,
      connections = connections,
      config = config,
      fields = fields,
      constants = read_constants(doc)
    ),
    class = "yxmd_workflow"
  )
}

read_nodes <- function(xml_nodes, ids) {
  find <- function(xpath) xml2::xml_find_first(xml_nodes, xpath)
  plugin <- xml2::xml_attr(find("./GuiSettings"), "Plugin")
  macro <- xml2::xml_attr(find("./EngineSettings"), "Macro")
  is_macro <- (is.na(plugin) | plugin == "") & !is.na(macro)
  plugin[is_macro] <- macro[is_macro]
  plugin[is.na(plugin)] <- ""

  label <- xml2::xml_text(find("./Properties/Annotation/Name"))
  auto <- xml2::xml_text(find("./Properties/Annotation/AnnotationText"))
  label[is.na(label) | label == ""] <- auto[is.na(label) | label == ""]
  label[is.na(label)] <- ""

  container <- vapply(xml_nodes, function(node) {
    # Nodes in a container sit in its <ChildNodes> element.
    parent <- xml2::xml_find_first(node, "./parent::ChildNodes/parent::Node")
    xml2::xml_attr(parent, "ToolID")
  }, character(1))
  switched_off <- vapply(xml_nodes, function(node) {
    own <- xml2::xml_find_first(
      node, "./Properties/Configuration/Disabled | ./Properties/Disabled"
    )
    is_true(xml2::xml_attr(own, "value"))
  }, logical(1))

  data.frame(
    tool_id = ids,
    tool = tool_name(plugin, is_macro),
    plugin = plugin,
    annotation = label,
    x = as.numeric(xml2::xml_attr(find("./GuiSettings/Position"), "x")),
    y = as.numeric(xml2::xml_attr(find("./GuiSettings/Position"), "y")),
    container = container,
    disabled = inherit_disabled(ids, container, switched_off),
    stringsAsFactors = FALSE
  )
}

# A tool is disabled when it, or any container around it, is switched off.
inherit_disabled <- function(ids, container, switched_off) {
  parent <- match(container, ids)
  repeat {
    updated <- switched_off | (!is.na(parent) & switched_off[parent])
    updated[is.na(updated)] <- FALSE
    if (identical(updated, switched_off)) {
      return(switched_off)
    }
    switched_off <- updated
  }
}

# "AlteryxBasePluginsGui.Filter.Filter" becomes "Filter".
tool_name <- function(plugin, is_macro) {
  short <- sub("^.*\\.", "", plugin)
  known <- c(
    AlteryxSelect = "Select", DbFileInput = "Input Data",
    DbFileOutput = "Output Data", TextInput = "Text Input",
    RecordID = "Record ID", BrowseV2 = "Browse", TextBox = "Comment",
    ToolContainer = "Container", HtmlBox = "Explorer Box"
  )
  hit <- match(short, names(known))
  short[!is.na(hit)] <- unname(known)[hit[!is.na(hit)]]
  # "MultiRowFormula" becomes "Multi Row Formula".
  other <- is.na(hit) & !is_macro
  short[other] <- gsub("([a-z0-9])([A-Z])", "\\1 \\2", short[other])
  short[is_macro] <- paste("Macro", basename(gsub("\\\\", "/", plugin[is_macro])))
  short[short == ""] <- "Unknown tool"
  short
}

read_connections <- function(doc) {
  links <- xml2::xml_find_all(doc, "/AlteryxDocument/Connections/Connection")
  origin <- xml2::xml_find_first(links, "./Origin")
  target <- xml2::xml_find_first(links, "./Destination")
  out <- data.frame(
    from = xml2::xml_attr(origin, "ToolID"),
    from_anchor = xml2::xml_attr(origin, "Connection"),
    to = xml2::xml_attr(target, "ToolID"),
    to_anchor = xml2::xml_attr(target, "Connection"),
    name = xml2::xml_attr(links, "name"),
    stringsAsFactors = FALSE
  )
  if (anyNA(out$from) || anyNA(out$to)) {
    stop("A <Connection> has no origin or no destination tool.", call. = FALSE)
  }
  out$from_anchor[is.na(out$from_anchor)] <- "Output"
  out$to_anchor[is.na(out$to_anchor)] <- "Input"
  out$name[is.na(out$name)] <- ""
  out
}

# Field names and types that Alteryx cached for the first output of a tool.
read_fields <- function(node) {
  found <- xml2::xml_find_all(node, "./Properties/MetaInfo[1]/RecordInfo/Field")
  data.frame(
    name = xml2::xml_attr(found, "name"),
    type = xml2::xml_attr(found, "type"),
    size = xml2::xml_attr(found, "size"),
    stringsAsFactors = FALSE
  )
}

read_constants <- function(doc) {
  found <- xml2::xml_find_all(
    doc, "/AlteryxDocument/Properties/Constants/Constant"
  )
  text <- function(tag) xml2::xml_text(xml2::xml_find_first(found, tag))
  user <- text("./Namespace") %in% "User"
  stats::setNames(text("./Value")[user], text("./Name")[user])
}

#' @export
print.yxmd_workflow <- function(x, ...) {
  active <- !x$nodes$disabled
  cat("<Alteryx workflow> ", x$name, "\n", sep = "")
  cat(
    nrow(x$nodes), " tools (", sum(!active), " disabled), ",
    nrow(x$connections), " connections\n",
    sep = ""
  )
  if (nrow(x$nodes) > 0L) {
    order <- workflow_order(x)$order
    shown <- utils::head(order, 20L)
    at <- match(shown, x$nodes$tool_id)
    text <- one_line(x$nodes$annotation[at])
    cat(paste0(
      "  [", format(shown, justify = "right"), "] ", x$nodes$tool[at],
      ifelse(text == "", "", paste0(": ", text)),
      ifelse(active[at], "", " (disabled)"), "\n"
    ), sep = "")
    if (length(order) > 20L) {
      cat("  ... and ", length(order) - 20L, " more\n", sep = "")
    }
  }
  invisible(x)
}

#' @export
summary.yxmd_workflow <- function(object, ...) {
  nodes <- object$nodes
  counts <- sort(table(nodes$tool), decreasing = TRUE)
  has_code <- !nodes$disabled & !nodes$tool %in% silent_tools()
  # A tool that only feeds a Browse tool still counts as a last tool.
  onward <- object$connections$to %in% nodes$tool_id[has_code]
  structure(
    list(
      name = object$name,
      version = object$version,
      tools = data.frame(
        tool = names(counts), count = as.vector(counts),
        stringsAsFactors = FALSE
      ),
      starts = nodes$tool_id[has_code & !nodes$tool_id %in% object$connections$to],
      ends = nodes$tool_id[has_code & !nodes$tool_id %in% object$connections$from[onward]],
      disabled = nodes$tool_id[nodes$disabled],
      connections = nrow(object$connections)
    ),
    class = "summary.yxmd_workflow"
  )
}

#' @export
print.summary.yxmd_workflow <- function(x, ...) {
  list_ids <- function(ids) if (length(ids)) paste(ids, collapse = ", ") else "none"
  cat("Workflow: ", x$name, "\n", sep = "")
  if (!is.na(x$version)) {
    cat("Alteryx version: ", x$version, "\n", sep = "")
  }
  cat("Connections: ", x$connections, "\n", sep = "")
  cat("First tools (by ID): ", list_ids(x$starts), "\n", sep = "")
  cat("Last tools (by ID): ", list_ids(x$ends), "\n", sep = "")
  cat("Disabled tools (by ID): ", list_ids(x$disabled), "\n\n", sep = "")
  print(x$tools, row.names = FALSE)
  invisible(x)
}

# Puts tools in an order where every tool comes after the tools that feed it.
# Tools that could go in any order are taken by ToolID, so that the result is
# always the same. `cycle` holds the tools that form a loop.
workflow_order <- function(workflow) {
  ids <- workflow$nodes$tool_id
  ids <- ids[order(suppressWarnings(as.numeric(ids)), ids)]
  from <- workflow$connections$from
  to <- workflow$connections$to
  done <- character()
  repeat {
    left <- setdiff(ids, done)
    if (length(left) == 0L) break
    waiting <- to[!from %in% done]
    ready <- setdiff(left, waiting)
    if (length(ready) == 0L) break
    done <- c(done, ready[1L])
  }
  list(order = c(done, left), cycle = left)
}
