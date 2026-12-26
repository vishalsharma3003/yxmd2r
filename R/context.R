# The columns that are known to be in a table while converting. `complete` is
# FALSE when the workflow file does not list all columns. `default` is the type
# of a column that is not listed.
new_schema <- function(name = character(), type = character(), size = NULL,
                       whole = NULL, complete = TRUE, default = "unknown") {
  fields <- data.frame(name = name, type = type, stringsAsFactors = FALSE)
  fields$size <- if (is.null(size)) rep(Inf, length(name)) else size
  fields$whole <- if (is.null(whole)) rep(FALSE, length(name)) else whole
  list(fields = fields, complete = complete, default = default)
}

# A schema from Alteryx types and sizes.
alteryx_schema <- function(name, type, size, ...) {
  types <- lapply(type, field_type)
  new_schema(
    name, vapply(types, `[[`, "", "type"),
    vapply(seq_along(name), function(i) {
      if (types[[i]]$type == "str") text_size(size[i]) else Inf
    }, numeric(1)),
    vapply(types, `[[`, logical(1), "whole"), ...
  )
}

find_name <- function(name, among) {
  at <- match(name, among)
  # Alteryx does not distinguish upper and lower case in field names.
  if (is.na(at)) match(tolower(name), tolower(among)) else at
}

schema_field <- function(schema, name) {
  at <- find_name(name, schema$fields$name)
  if (is.na(at)) {
    list(name = name, type = schema$default, size = Inf, whole = FALSE)
  } else {
    as.list(schema$fields[at, ])
  }
}

# Adds or replaces a column.
schema_set <- function(schema, name, value) {
  at <- match(name, schema$fields$name)
  if (is.na(at)) at <- nrow(schema$fields) + 1L
  type <- if (value$type == "null") "unknown" else value$type
  schema$fields[at, ] <- list(name, type, value$size, value$whole)
  schema
}

# Holds the state of one conversion: the chosen style, the input columns of the
# current tool, and everything that has to be reported.
new_context <- function(workflow, style, match_order) {
  ctx <- new.env(parent = emptyenv())
  ctx$workflow <- workflow
  ctx$style <- style
  ctx$tidy <- style == "tidyverse"
  ctx$match_order <- match_order
  ctx$constants <- workflow$constants
  ctx$tool_id <- NA_character_
  ctx$schema <- new_schema()
  ctx$quiet <- FALSE
  ctx$assumptions <- character()
  ctx$files <- character()
  ctx$issues <- data.frame(
    tool_id = character(), kind = character(), message = character(),
    stringsAsFactors = FALSE
  )

  report <- function(kind, text) {
    if (ctx$quiet) return(invisible())
    row <- data.frame(
      tool_id = ctx$tool_id, kind = kind, message = one_line(text),
      stringsAsFactors = FALSE
    )
    ctx$issues <- unique(rbind(ctx$issues, row))
    invisible()
  }
  # Something that a person has to finish or check.
  ctx$todo <- function(...) report("todo", paste0(...))
  # Something that is good to know.
  ctx$note <- function(...) report("note", paste0(...))
  # The whole tool cannot be converted.
  ctx$unsupported <- function(...) report("unsupported", paste0(...))
  # General assumptions are listed once, at the top of the script.
  ctx$assume <- function(...) {
    ctx$assumptions <- union(ctx$assumptions, c(...))
  }
  ctx$quietly <- function(expr) {
    before <- ctx$quiet
    ctx$quiet <- TRUE
    on.exit(ctx$quiet <- before)
    force(expr)
  }
  ctx$find_field <- function(name) {
    known <- !is.na(find_name(name, ctx$schema$fields$name))
    if (!known && ctx$schema$complete) {
      ctx$todo("The field [", name, "] is not in the incoming data.")
    }
    schema_field(ctx$schema, name)
  }
  ctx
}

# General assumptions about Alteryx behaviour, by topic.
assumption_table <- function() {
  c(
    null = "Null = Null is true. Any other comparison with Null is false, except != which is true.",
    text = "Text comparisons with = and IN are case-sensitive.",
    numbers = "Whole numbers are stored as R doubles, so large values do not overflow.",
    datetime = "Date-times are kept in UTC, so clock changes never alter them.",
    sort = "Null sorts before all other values. Text sorts by character code (A-Z before a-z).",
    dictionary = "Dictionary order ignores case, with lower case first for equal words.",
    join = "Null keys match each other in a Join. Joined rows are sorted by the join fields.",
    rename = "Right-hand fields that also exist on the left get the prefix Right_.",
    summarize = "Summaries skip nulls. A group with only nulls gives Null, also for Sum.",
    deviation = "Standard deviation and variance use the sample formula (n - 1).",
    unique = "Unique keeps the first row of each group and sorts by the unique fields.",
    csv = "Alteryx reads all CSV columns as text. An empty CSV cell is Null."
  )
}
