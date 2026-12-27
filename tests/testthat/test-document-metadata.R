test_that("dfm conversion keeps document names and metadata in order", {
  toks <- tokens(c(z = "one two", empty = "", a = "two"))
  toks$group <- c("first", "second", "third")
  dfm <- quanteda::dfm(toks)
  restored <- as.tokens(dfm)
  expect_identical(names(restored), names(toks))
  expect_identical(quanteda::docnames(restored), quanteda::docnames(toks))
  expect_identical(quanteda::docid(restored), quanteda::docid(toks))
  expect_identical(docvars(restored), docvars(toks))

  model <- fit(LDA(dfm, K = 2), 1, displayProgress = FALSE)
  expect_identical(rownames(coef(model)$theta), names(toks))
  expect_identical(unique(melt(model)$.id), names(toks))
  expect_identical(token_assignments(model)$.id, c("z", "z", "a"))
})

test_that("melt works without document variables", {
  toks <- tokens(c(z = "one two", a = "two"))
  model <- fit(LDA(toks, K = 2), 1, displayProgress = FALSE)
  expect_identical(melt(model, include_docvars = TRUE), melt(model))
})

test_that("model columns and conflicting document variables are preserved", {
  toks <- tokens(c(z = "one two", a = "two"))
  toks$.id <- c("source-z", "source-a")
  toks$.id.1 <- 1:2
  toks$topic <- c("A", "B")
  toks$.date <- as.Date("2024-01-01") + 0:1
  toks$.sentiment <- c(0.5, -0.5)
  model <- fit(LDA(toks, K = 2), 1, displayProgress = FALSE)

  result <- melt(model, include_docvars = TRUE)
  plain <- melt(model)
  expect_identical(result[, names(plain), with = FALSE], plain)
  expect_identical(result$topic.1, toks$topic[match(result$.id, names(toks))])
  dates <- sentopics_date(model, include_docvars = TRUE)
  scores <- sentopics_sentiment(model, include_docvars = TRUE)
  for (out in list(result, dates, scores)) {
    expect_identical(anyDuplicated(names(out)), 0L)
    i <- match(out$.id, names(toks))
    expect_identical(out$.id.1, toks$.id.1[i])
    expect_identical(out$.id.2, toks$.id[i])
  }
  expect_identical(docvars(model), docvars(toks))
})

test_that("fresh and cached sentiment include each column once", {
  toks <- tokens(c(z = "good outlook", a = "bad outlook"))
  toks$.id <- c("A", "B")
  for (constructor in list(JST, rJST)) {
    model <- constructor(toks, K = 2, lexicon = LoughranMcDonald)
    model <- fit(model, 1, displayProgress = FALSE)
    fresh <- suppressMessages(sentopics_sentiment(model, include_docvars = TRUE))
    cached <- sentopics_sentiment(model, include_docvars = TRUE, quiet = TRUE)
    expect_identical(fresh, cached)
    expect_identical(anyDuplicated(names(fresh)), 0L)
    expect_identical(fresh$.id, names(toks))
    expect_identical(fresh$.id.1, toks$.id)
    expect_identical(fresh$.sentiment, docvars(model, ".sentiment"))
  }
})
