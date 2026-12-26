csv <- function(...) {
  path <- tempfile(fileext = ".csv")
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(c(...)), con, useBytes = TRUE)
  path
}
result <- data.frame(id = c(1, 2, 3), name = c("a", NA, "C"), v = c(1.5, NA, 3))

test_that("equal tables are equal in any row order", {
  check <- yxmd_compare(result, csv("id,name,v", "3,C,3.0", "1,a,1.50", "2,,"))
  expect_true(check$equal)
  expect_output(print(check), "tables are the same")
  strict <- yxmd_compare(result, csv("id,name,v", "3,C,3.0", "1,a,1.50", "2,,"), ignore_row_order = FALSE)
  expect_false(strict$equal)
  expect_equal(strict$columns$differences, c(3, 3, 3))
})

test_that("numeric tolerance is used", {
  file <- csv("id,name,v", "1,a,1.5001", "2,,", "3,C,3")
  expect_false(yxmd_compare(result, file)$equal)
  expect_true(yxmd_compare(result, file, tolerance = 0.001)$equal)
  expect_false(yxmd_compare(result, file, tolerance = 0)$equal)
})

test_that("differences name the row, the column and both values", {
  check <- yxmd_compare(result, csv("id,name,v", "1,A,1.5", "2,,7", "3,C,oops"), by = "id")
  expect_equal(check$differences$column, c("name", "v", "v"))
  expect_equal(check$differences$row, c(1, 2, 3))
  expect_equal(check$differences$r, c("a", NA, "3"))
  expect_equal(check$differences$alteryx, c("A", "7", "oops"))
  expect_output(print(check, n = 2), "and 1 more")
})

test_that("rows and columns without a partner are reported", {
  check <- yxmd_compare(result, csv("id,name,extra", "1,a,x", "4,b,y"), by = "id")
  expect_false(check$equal)
  expect_equal(check$only_in_r, "v")
  expect_equal(check$only_in_alteryx, "extra")
  expect_equal(check$rows, c(r = 3, alteryx = 2))
  expect_equal(check$unmatched, data.frame(key = c("2", "3", "4"), only_in = c("r", "r", "alteryx")))
  expect_output(print(check), "Rows without a partner")
  expect_false(yxmd_compare(result, csv("id,name,v", "1,a,1.5"))$equal)
  expect_equal(nrow(yxmd_compare(result, csv("other", "1"))$differences), 0)
})

test_that("dates, date-times and logical values are compared by value", {
  data <- data.frame(
    d = as.Date(c("2024-01-05", NA)), l = c(TRUE, FALSE), x = c(NA, NA),
    t = as.POSIXct(c("2024-01-05 00:00:00", "2024-01-05 10:00:00"), tz = "UTC")
  )
  file <- csv("d,l,x,t", "2024-01-05,True,,2024-01-05", ",0,,2024-01-05 10:00:00")
  expect_true(yxmd_compare(data, file)$equal)
  file <- csv("d,l,x,t", "2024-01-06,maybe,q,2024-01-05", ",0,,2024-01-05 10:00:01")
  expect_equal(yxmd_compare(data, file, ignore_row_order = FALSE)$columns$differences, rep(1, 4))
})

test_that("types can be checked", {
  data <- data.frame(a = c("1", "2"), b = c("x", "y"), c = c("", NA), d = 1:2, e = "2024-01-01", f = "True", g = "2024-01-01 10:00:00")
  file <- csv("a,b,c,d,e,f,g", "1,x,,1,2024-01-01,True,2024-01-01 10:00:00", "2,y,,2,2024-01-01,True,2024-01-01 10:00:00")
  expect_true(yxmd_compare(data, file)$equal)
  check <- yxmd_compare(data, file, check_types = TRUE)
  expect_false(check$equal)
  expect_equal(check$type_differences$column, c("a", "e", "f", "g"))
  expect_equal(check$type_differences$alteryx, c("number", "date", "logical", "datetime"))
})

test_that("other delimiters, encodings and special characters work", {
  data <- stats::setNames(data.frame("na\u00efve \"q\""), "caf\u00e9 (%)")
  expect_true(yxmd_compare(data, csv("\ufeffcaf\u00e9 (%)", "\"na\u00efve \"\"q\"\"\""))$equal)
  path <- tempfile()
  con <- file(path, open = "wb")
  writeLines(iconv(c("caf\u00e9 (%);z", "na\u00efve;1"), "UTF-8", "latin1"), con, useBytes = TRUE)
  close(con)
  data <- stats::setNames(data.frame("na\u00efve", 1L), c("caf\u00e9 (%)", "z"))
  expect_true(yxmd_compare(data, path, delim = ";", encoding = "latin1")$equal)
})

test_that("empty tables can be compared", {
  expect_true(yxmd_compare(result[0, ], csv("id,name,v"))$equal)
})

test_that("wrong input gives clear errors", {
  file <- csv("id", "1", "1")
  expect_error(yxmd_compare(1, file), "data frame")
  expect_error(yxmd_compare(result, "none.csv"), "existing file")
  expect_error(yxmd_compare(result, file, tolerance = -1), "0 or more")
  expect_error(yxmd_compare(result, file, by = "nope"), "Not found: nope")
  expect_error(yxmd_compare(result, file, by = "id"), "more than once")
  expect_error(yxmd_compare(result, file, ignore_row_order = "yes"), "TRUE or FALSE")
})

test_that("a generated script and its Alteryx export can be compared", {
  skip_if_no_styles()
  script <- yxmd_to_r(system.file("extdata", "regional_sales.yxmd", package = "yxmd2r"))
  out <- run_script(script)$sort_7
  expect_true(yxmd_compare(out, csv("Region,Total_Sales,Orders", "South,250.5,2", "North,651.5,3"))$equal)
})
