# The generated scripts must run without this package, so the few functions
# they need are copied into them from inst/helpers/helpers.R.

helper_cache <- new.env(parent = emptyenv())

helper_library <- function() {
  if (is.null(helper_cache$blocks)) {
    lines <- readLines(
      system.file("helpers", "helpers.R", package = "yxmd2r", mustWork = TRUE),
      encoding = "UTF-8"
    )
    starts <- grep("^ax_[a-z_]+ <- function", lines)
    names <- sub(" <- .*", "", lines[starts])
    # A block starts with the comment lines directly above the function.
    tops <- vapply(starts, function(i) {
      while (i > 1L && startsWith(lines[i - 1L], "#")) i <- i - 1L
      i
    }, numeric(1))
    ends <- c(tops[-1L] - 1L, length(lines))
    blocks <- Map(function(from, to) {
      block <- lines[from:to]
      block[seq_len(max(which(block != "")))]
    }, tops, ends)
    helper_cache$blocks <- stats::setNames(blocks, names)
  }
  helper_cache$blocks
}

# Names of the helpers that a piece of code calls, directly or not.
helpers_used <- function(code) {
  blocks <- helper_library()
  used <- character()
  text <- code
  repeat {
    found <- unique(unlist(regmatches(text, gregexpr("\\bax_[a-z_]+\\b", text))))
    new <- setdiff(intersect(names(blocks), found), used)
    if (length(new) == 0L) break
    used <- c(used, new)
    text <- unlist(blocks[new])
  }
  names(blocks)[names(blocks) %in% used]
}

todo_helper <- function(unsupported) {
  if (unsupported == "stop") {
    c(
      "# Stops the script at a step that could not be converted.",
      "ax_todo <- function(what) {",
      "  stop(\"Not converted from Alteryx: \", what, call. = FALSE)",
      "}"
    )
  } else {
    c(
      "# Marks a step that could not be converted, and gives missing values.",
      "ax_todo <- function(what) {",
      "  warning(\"Not converted from Alteryx: \", what, call. = FALSE)",
      "  NA",
      "}"
    )
  }
}
