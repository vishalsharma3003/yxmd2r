# Writes a parsed expression with brackets, to show how it was grouped.
show <- function(text) {
  walk <- function(x) {
    args <- vapply(x$args, walk, "")
    switch(x$type,
      number = , logical = as.character(x$value),
      string = paste0("'", x$value, "'"),
      field = paste0("[", x$value, "]"),
      binary = paste0("(", args[1], " ", x$op, " ", args[2], ")"),
      paste0(if (x$type == "call") x$value else x$type, "(", paste(args, collapse = ", "), ")")
    )
  }
  walk(parse_expression(text))
}

test_that("operators bind in the right order", {
  expect_equal(show("1 + 2 * 3"), "(1 + (2 * 3))")
  expect_equal(show("(1 + 2) * 3"), "((1 + 2) * 3)")
  expect_equal(show("8 - 4 - 2"), "((8 - 4) - 2)")
  expect_equal(show("[a] = 1 OR [b] = 2 AND [c] = 3"), "(([a] == 1) or (([b] == 2) and ([c] == 3)))")
  expect_equal(show("NOT [a] = 1 && [b] <> 2"), "(not(([a] == 1)) and ([b] != 2))")
  expect_equal(show("!IsNull([a]) || [b] != 2"), "(not(IsNull([a])) or ([b] != 2))")
  expect_equal(show("-[a] * -2"), "(negate([a]) * -2)")
  expect_equal(show("+3 - +[a]"), "(3 - [a])")
})

test_that("all kinds of values are read", {
  expect_equal(show("\"it's\" + 'a \"b\"'"), "('it's' + 'a \"b\"')")
  expect_equal(show("\"C:\\temp\\\""), "'C:\\temp\\'")
  expect_equal(show("1.5e3 + .5"), "(1500 + 0.5)")
  expect_equal(show("Amount > 1"), "([Amount] > 1)")
  expect_equal(show("[Odd name (%)] == TRUE"), "([Odd name (%)] == TRUE)")
  expect_equal(show("PI()"), "PI()")
})

test_that("IF, IN and comments are read", {
  expect_equal(
    show("if [a] > 1 then 'x' elseif [a] > 0 then 'y' else 'z' endif"),
    "if(([a] > 1), 'x', ([a] > 0), 'y', 'z')"
  )
  expect_equal(show("IF 1=1 THEN IF 2=2 THEN 1 ELSE 2 ENDIF ELSE 3 ENDIF"), "if((1 == 1), if((2 == 2), 1, 2), 3)")
  expect_equal(show("[a] in (1, 2)"), "in([a], 1, 2)")
  expect_equal(show("[a] NOT IN ('x')"), "not(in([a], 'x'))")
  expect_equal(show("1 // one\n + 2 /* two */"), "(1 + 2)")
  expect_equal(show("'http://x'"), "'http://x'")
})

test_that("mistakes give a message with the position", {
  expect_error(parse_expression(""), "empty")
  expect_error(parse_expression("1 +"), "end of the expression")
  expect_error(parse_expression("'open"), "not closed at character 1")
  expect_error(parse_expression("[open"), "not closed")
  expect_error(parse_expression("/* open"), "not closed")
  expect_error(parse_expression("1 # 2"), "Unexpected character '#' at character 3")
  expect_error(parse_expression("1 2"), "Unexpected '2'")
  expect_error(parse_expression("(1"), "Expected '\\)'")
  expect_error(parse_expression("IF 1 THEN 2 ENDIF"), "Expected ELSE")
  expect_error(parse_expression("THEN"), "Unexpected 'THEN'")
})
