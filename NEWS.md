# yxmd2r 0.1.0

First release.

* `read_yxmd()` reads an Alteryx workflow into an R object.
* `yxmd_to_r()` writes an R script in tidyverse or data.table style.
* `yxmd_coverage()` shows which tools in a workflow can be converted.
* `yxmd_view()` shows the workflow as a diagram next to its R code.
* `yxmd_compare()` compares R results with a CSV file from Alteryx.
* `yxmd_supported()` lists the supported tools and functions.

The supported tools are Text Input, Input Data and Output Data (CSV and
Excel), Select, Filter, Formula, Join, Union, Summarize, Sort, Unique, Sample
and Record ID.
