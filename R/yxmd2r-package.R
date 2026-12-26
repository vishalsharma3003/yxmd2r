#' yxmd2r: convert Alteryx workflows to R code
#'
#' The package reads an Alteryx Designer workflow (`.yxmd`) and writes an R
#' script that does the same work. The usual steps are:
#'
#' 1. [yxmd_coverage()] shows which tools can be converted.
#' 2. [yxmd_to_r()] writes the R script.
#' 3. [yxmd_view()] shows the workflow next to its R code.
#' 4. [yxmd_compare()] checks the R result against a CSV file from Alteryx.
#'
#' [read_yxmd()] gives access to the tools and connections in a workflow, and
#' [yxmd_supported()] lists everything that can be converted.
#'
#' The conversion follows fixed rules. It never runs a workflow, and it does not
#' use the internet.
#'
#' This package is independent. It is not affiliated with or endorsed by
#' Alteryx, Inc. Alteryx is a trademark of Alteryx, Inc.
#'
#' @keywords internal
"_PACKAGE"
