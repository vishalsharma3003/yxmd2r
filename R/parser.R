# Tokenizer and recursive-descent parser for the Alteryx expression language.
#
# Grammar, from loosest to tightest binding:
#   or         := and ( (OR | ||) and )*
#   and        := not ( (AND | &&) not )*
#   not        := NOT not | comparison
#   comparison := sum ( (= == != <> < <= > >=) sum | [NOT] IN "(" list ")" )*
#   sum        := product ( (+ | -) product )*
#   product    := unary ( (* | /) unary )*
#   unary      := (- | + | !) unary | primary
#   primary    := number | string | [field] | name | call | "(" or ")" | if

expression_error <- function(..., pos = NULL) {
  where <- if (is.null(pos)) "" else paste0(" at character ", pos)
  stop(structure(
    class = c("yxmd_expression_error", "error", "condition"),
    list(message = paste0(..., where), call = NULL)
  ))
}

tokenize <- function(text) {
  chars <- strsplit(enc2utf8(text), "", fixed = TRUE)[[1L]]
  n <- length(chars)
  tokens <- list()
  add <- function(type, value, pos) {
    tokens[[length(tokens) + 1L]] <<- list(type = type, value = value, pos = pos)
  }
  slice <- function(from, to) {
    if (from > to) "" else paste(chars[from:to], collapse = "")
  }
  find_close <- function(mark, from) {
    ahead <- if (from <= n) which(chars[from:n] == mark) else integer()
    if (length(ahead) == 0L) NA_integer_ else from + ahead[1L] - 1L
  }

  i <- 1L
  while (i <= n) {
    ch <- chars[i]
    pair <- slice(i, min(i + 1L, n))
    if (grepl("^[[:space:]\u00a0]$", ch)) {
      i <- i + 1L
    } else if (pair == "//") {
      while (i <= n && !chars[i] %in% c("\n", "\r")) i <- i + 1L
    } else if (pair == "/*") {
      i <- i + 2L
      while (i < n && slice(i, i + 1L) != "*/") i <- i + 1L
      if (i >= n) expression_error("A /* comment is not closed")
      i <- i + 2L
    } else if (ch %in% c("\"", "'")) {
      # Alteryx has no escape character: the string ends at the next quote.
      end <- find_close(ch, i + 1L)
      if (is.na(end)) expression_error("A text value is not closed", pos = i)
      add("string", slice(i + 1L, end - 1L), i)
      i <- end + 1L
    } else if (ch == "[") {
      end <- find_close("]", i + 1L)
      if (is.na(end)) expression_error("A [field name] is not closed", pos = i)
      add("field", slice(i + 1L, end - 1L), i)
      i <- end + 1L
    } else if (grepl("[0-9]", ch) ||
      (ch == "." && i < n && grepl("[0-9]", chars[i + 1L]))) {
      rest <- slice(i, n)
      number <- regmatches(
        rest, regexpr("^([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][+-]?[0-9]+)?", rest)
      )
      add("number", number, i)
      i <- i + nchar(number)
    } else if (grepl("^[[:alpha:]_]$", ch)) {
      end <- i
      while (end < n && grepl("^[[:alnum:]_.]$", chars[end + 1L])) end <- end + 1L
      add("word", slice(i, end), i)
      i <- end + 1L
    } else if (pair %in% c("==", "!=", "<>", "<=", ">=", "&&", "||")) {
      add("op", pair, i)
      i <- i + 2L
    } else if (ch %in% c("+", "-", "*", "/", "=", "<", ">", "!", "(", ")", ",")) {
      add("op", ch, i)
      i <- i + 1L
    } else {
      expression_error("Unexpected character '", ch, "'", pos = i)
    }
  }
  add("end", "", n + 1L)
  tokens
}

parse_expression <- function(text) {
  tokens <- tokenize(text)
  at <- 1L

  peek <- function() tokens[[at]]
  advance <- function() {
    token <- tokens[[at]]
    at <<- at + 1L
    token
  }
  is_op <- function(...) peek()$type == "op" && peek()$value %in% c(...)
  is_word <- function(...) {
    peek()$type == "word" && toupper(peek()$value) %in% c(...)
  }
  describe <- function(token) {
    if (token$type == "end") "the end of the expression" else paste0("'", token$value, "'")
  }
  expect_op <- function(op) {
    if (!is_op(op)) {
      expression_error("Expected '", op, "' but found ", describe(peek()), pos = peek()$pos)
    }
    advance()
  }
  expect_word <- function(word) {
    if (!is_word(word)) {
      expression_error("Expected ", word, " but found ", describe(peek()), pos = peek()$pos)
    }
    advance()
  }
  binary <- function(op, left, right) {
    list(type = "binary", op = op, args = list(left, right))
  }

  parse_or <- function() {
    left <- parse_and()
    while (is_op("||") || is_word("OR")) {
      advance()
      left <- binary("or", left, parse_and())
    }
    left
  }
  parse_and <- function() {
    left <- parse_not()
    while (is_op("&&") || is_word("AND")) {
      advance()
      left <- binary("and", left, parse_not())
    }
    left
  }
  parse_not <- function() {
    if (is_word("NOT")) {
      advance()
      return(list(type = "not", args = list(parse_not())))
    }
    parse_comparison()
  }
  parse_comparison <- function() {
    left <- parse_sum()
    repeat {
      if (is_op("=", "==", "!=", "<>", "<", "<=", ">", ">=")) {
        op <- advance()$value
        op <- switch(op, "=" = "==", "<>" = "!=", op)
        left <- binary(op, left, parse_sum())
      } else if (is_word("IN") || (is_word("NOT") && next_is_in())) {
        negate <- is_word("NOT")
        if (negate) advance()
        advance()
        left <- list(type = "in", args = c(list(left), parse_list()))
        if (negate) left <- list(type = "not", args = list(left))
      } else {
        return(left)
      }
    }
  }
  next_is_in <- function() {
    ahead <- tokens[[min(at + 1L, length(tokens))]]
    ahead$type == "word" && toupper(ahead$value) == "IN"
  }
  parse_sum <- function() {
    left <- parse_product()
    while (is_op("+", "-")) {
      op <- advance()$value
      left <- binary(op, left, parse_product())
    }
    left
  }
  parse_product <- function() {
    left <- parse_unary()
    while (is_op("*", "/")) {
      op <- advance()$value
      left <- binary(op, left, parse_unary())
    }
    left
  }
  parse_unary <- function() {
    if (is_op("!")) {
      advance()
      return(list(type = "not", args = list(parse_unary())))
    }
    if (is_op("-")) {
      advance()
      inner <- parse_unary()
      if (inner$type == "number") {
        inner$value <- -inner$value
        return(inner)
      }
      return(list(type = "negate", args = list(inner)))
    }
    if (is_op("+")) {
      advance()
      return(parse_unary())
    }
    parse_primary()
  }
  parse_list <- function() {
    expect_op("(")
    items <- list()
    if (!is_op(")")) {
      items[[1L]] <- parse_or()
      while (is_op(",")) {
        advance()
        items[[length(items) + 1L]] <- parse_or()
      }
    }
    expect_op(")")
    items
  }
  parse_if <- function() {
    # Conditions and results alternate, and the ELSE result comes last.
    args <- list()
    repeat {
      args[[length(args) + 1L]] <- parse_or()
      expect_word("THEN")
      args[[length(args) + 1L]] <- parse_or()
      if (!is_word("ELSEIF")) break
      advance()
    }
    expect_word("ELSE")
    args[[length(args) + 1L]] <- parse_or()
    expect_word("ENDIF")
    list(type = "if", args = args)
  }
  parse_primary <- function() {
    token <- advance()
    if (token$type == "number") {
      return(list(type = "number", value = as.numeric(token$value), args = list()))
    }
    if (token$type == "string") {
      return(list(type = "string", value = token$value, args = list()))
    }
    if (token$type == "field") {
      return(list(type = "field", value = token$value, args = list()))
    }
    if (token$type == "op" && token$value == "(") {
      inner <- parse_or()
      expect_op(")")
      return(inner)
    }
    if (token$type == "word") {
      word <- toupper(token$value)
      if (word == "IF") {
        return(parse_if())
      }
      if (is_op("(")) {
        return(list(type = "call", value = token$value, args = parse_list()))
      }
      if (word %in% c("TRUE", "FALSE")) {
        return(list(type = "logical", value = word == "TRUE", args = list()))
      }
      if (!word %in% c("THEN", "ELSE", "ELSEIF", "ENDIF", "AND", "OR", "IN", "NOT")) {
        # Simple field names may be written without brackets.
        return(list(type = "field", value = token$value, args = list()))
      }
    }
    expression_error("Unexpected ", describe(token), pos = token$pos)
  }

  if (peek()$type == "end") {
    expression_error("The expression is empty")
  }
  out <- parse_or()
  if (peek()$type != "end") {
    expression_error("Unexpected ", describe(peek()), pos = peek()$pos)
  }
  out
}

# All field names used in an expression.
expression_fields <- function(ast) {
  own <- if (ast$type == "field") ast$value
  unique(c(own, unlist(lapply(ast$args, expression_fields))))
}
