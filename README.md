
<!-- README.md is generated from README.Rmd. Please edit that file. -->

# yxmd2r

<!-- badges: start -->

[![R-CMD-check](https://github.com/vishalsharma3003/yxmd2r/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/vishalsharma3003/yxmd2r/actions/workflows/R-CMD-check.yaml)
[![test-coverage](https://github.com/vishalsharma3003/yxmd2r/actions/workflows/test-coverage.yaml/badge.svg)](https://github.com/vishalsharma3003/yxmd2r/actions/workflows/test-coverage.yaml)
[![License:
MIT](https://img.shields.io/badge/license-MIT-blue.svg)](https://vishalsharma3003.github.io/yxmd2r/LICENSE.html)
<!-- badges: end -->

yxmd2r turns Alteryx workflows (`.yxmd` files) into R scripts that
people can read, run and change. You choose the kind of R code:
tidyverse or data.table.

- You do not need Alteryx to convert a workflow.
- A workflow is only read. It is never run, and nothing is sent over the
  internet.
- The scripts do not need this package.
- Anything that cannot be converted is marked with a `TODO` and a
  warning. It is never left out silently.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("vishalsharma3003/yxmd2r")
```

## Example

The package has a small example workflow. It takes orders, works out the
sales, adds the region of each store, and gives the total per region.

**Before: the Alteryx workflow**

<img src="man/figures/README-workflow.svg" alt="Diagram of the example workflow: orders are filtered, sales are worked out, regions are joined, and totals per region are sorted." width="100%" />

**After: the R code**

``` r
library(yxmd2r)

path <- system.file("extdata", "regional_sales.yxmd", package = "yxmd2r")
yxmd_to_r(path)
```

This is the code for tools 3 to 7. The full script also has the input
data and a list of the assumptions that were made.

``` r
# [3] Filter: Orders with units ---------------------------------------------
# Alteryx: !IsNull([Units]) AND [Units] > 0
filter_3_true <- text_input_1 |>
  filter(!is.na(Units) & Units > 0)

# [4] Formula: Sales and size -----------------------------------------------
# Alteryx: [Sales] = [Units] * [Price]
# Alteryx: [Size] = IF [Sales] >= 250 THEN "Large" ELSEIF [Sales] >= 100 THEN "Medium" ELSE "Small" ENDIF
formula_4 <- filter_3_true |>
  mutate(
    Sales = Units * Price,
    Size = case_when(
      Sales >= 250 ~ "Large",
      Sales >= 100 ~ "Medium",
      .default = "Small"
    )
  )

# [5] Join: Add the region --------------------------------------------------
join_5_right <- text_input_2 |>
  rename(Right_StoreID = StoreID)
join_5 <- formula_4 |>
  inner_join(
    join_5_right,
    by = join_by(StoreID == Right_StoreID),
    keep = TRUE,
    relationship = "many-to-many"
  ) |>
  arrange(!is.na(StoreID), StoreID) |>
  select(-Right_StoreID)
join_5_left_only <- formula_4 |>
  anti_join(text_input_2, by = join_by(StoreID)) |>
  arrange(!is.na(StoreID), StoreID)

# [6] Summarize: Total per region -------------------------------------------
summarize_6 <- join_5 |>
  summarise(
    Total_Sales = ax_summary(Sales, sum),
    Orders = n(),
    .by = Region
  ) |>
  arrange(!is.na(Region), Region)

# [7] Sort: Largest first ---------------------------------------------------
sort_7 <- summarize_6 |>
  arrange(is.na(Total_Sales), desc(Total_Sales))
```

To save the script and run it:

``` r
script <- file.path(tempdir(), "regional_sales.R")
yxmd_to_r(path, path = script)

source(script)
as.data.frame(sort_7)
#>   Region Total_Sales Orders
#> 1  North       651.5      3
#> 2  South       250.5      2
```

For data.table code, use `yxmd_to_r(path, style = "data.table")`. The
first steps then look like this:

``` r
# [3] Filter: Orders with units ---------------------------------------------
# Alteryx: !IsNull([Units]) AND [Units] > 0
filter_3_true <- text_input_1[!is.na(Units) & Units > 0]

# [4] Formula: Sales and size -----------------------------------------------
formula_4 <- copy(filter_3_true)
# Alteryx: [Sales] = [Units] * [Price]
formula_4[, Sales := Units * Price]
# Alteryx: [Size] = IF [Sales] >= 250 THEN "Large" ELSEIF [Sales] >= 100 THEN "Medium" ELSE "Small" ENDIF
formula_4[, Size :=
  fcase(Sales >= 250, "Large", Sales >= 100, "Medium", default = "Small")]
```

## See the workflow and the code side by side

`yxmd_view(path)` opens a page with the workflow on the left and its R
code on the right. Point at a tool to highlight its code. [Try it with
the example
workflow](https://vishalsharma3003.github.io/yxmd2r/example.html).

[<img src="man/figures/view.png" alt="A page with the workflow diagram on the left and the R code on the right. The Join tool and its code are highlighted." width="100%" />](https://vishalsharma3003.github.io/yxmd2r/example.html)

## Check before and after

Find out how much of a workflow can be converted before you start:

``` r
yxmd_coverage(system.file("extdata", "needs_work.yxmd", package = "yxmd2r"))
#> <Conversion coverage> needs_work
#> 70% overall: 3 supported, 1 partial, 1 unsupported (0 not needed)
#> 
#>   [1] Text Input         supported
#>   [2] Formula            partial
#>         The function DateTimeWorkDays() is not supported.
#>   [3] Multi Row Formula  unsupported
#>         The Multi Row Formula tool
#>         (AlteryxBasePluginsGui.MultiRowFormula.MultiRowFormula) is not
#>         supported.
#>   [4] Sort               supported
#>   [5] Filter             supported
```

Afterwards, compare the R result with a CSV file that Alteryx saved:

``` r
from_alteryx <- tempfile(fileext = ".csv")
writeLines(c("Region,Total_Sales,Orders", "South,250.50,2", "North,651.50,3"), from_alteryx)

yxmd_compare(sort_7, from_alteryx)
#> <Comparison of R and Alteryx output>
#> The tables are the same.
#> Rows: 2 in R, 2 in Alteryx
#> Columns compared: 3
```

## What can be converted

| Area             | Tools                                                    |
|------------------|----------------------------------------------------------|
| Input and output | Text Input, Input Data and Output Data (CSV and Excel)   |
| Preparation      | Select, Filter, Formula, Sort, Unique, Sample, Record ID |
| Combining        | Join, Union                                              |
| Summaries        | Summarize                                                |

Formulas are read by a parser for the Alteryx expression language, not
by replacing text. It knows 89 functions. See [Supported tools and
assumptions](https://vishalsharma3003.github.io/yxmd2r/articles/supported-tools.html)
for the details and the limits.

## Not checked against Alteryx itself

This version was built and tested with invented example data and the
public Alteryx documentation. Its results have not been compared with
output from a real copy of Alteryx. Use `yxmd_compare()` on your own
workflows before you rely on a converted script, and please [report any
difference](https://github.com/vishalsharma3003/yxmd2r/issues).

## Independence

This package is independent. It is not affiliated with or endorsed by
Alteryx, Inc. Alteryx is a trademark of Alteryx, Inc.
