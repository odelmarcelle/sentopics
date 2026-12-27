test_that("resetting topic labels restores raw and scaled sentiment columns", {
  model <- rJST(ECB_press_conferences_tokens[1:8], K = 2,
                lexicon = LoughranMcDonald)
  model <- fit(model, 2, displayProgress = FALSE)
  sentopics_date(model) <- as.Date("2020-01-01") + 0:7
  suppressMessages(sentiment_series(model, period = "day", as.xts = FALSE))
  original <- docvars(model)

  expect_error(
    sentopics_labels(model) <- list(topic = c("topic1_scaled", "b")), "_scaled"
  )
  expect_identical(docvars(model), original)
  sentopics_labels(model) <- list(topic = c("Y", "X"))
  expect_identical(docvars(model, ".s_Y_scaled"), original$.s_topic1_scaled)
  sentopics_labels(model) <- NULL
  expect_identical(docvars(model), original)
})

test_that("sentiment relabeling updates derived scores and resets the lexicon", {
  toks <- tokens(c(a = "good outlook", b = "bad outlook"))
  for (constructor in list(JST, rJST)) {
    model <- constructor(toks, K = 2, lexicon = LoughranMcDonald)
    model <- fit(model, 2, displayProgress = FALSE)
    labels <- sentopics_labels(model, flat = FALSE)
    vocabulary <- data.table::copy(model$vocabulary)
    original <- suppressMessages(sentopics_sentiment(model))
    model$tokens$.sentiment_scaled <- c(1, -1)
    named <- c(a = "negative", b = "flat", c = "positive")
    sentopics_labels(model) <- list(sentiment = named)
    expect_identical(levels(model$vocabulary$lexicon), unname(named))
    expect_identical(levels(melt(model)$sent), unname(named))
    expect_identical(model$tokens$.sentiment_scaled, c(1, -1))
    sentopics_labels(model) <- list(sentiment = rev(labels$sentiment))
    expect_identical(attr(model$vocabulary, "original_sentiments"), labels$sentiment)
    expect_identical(levels(token_assignments(model)$lexicon), rev(labels$sentiment))
    expect_null(model$tokens$.sentiment)
    expect_null(model$tokens$.sentiment_scaled)
    reversed <- suppressMessages(sentopics_sentiment(model))
    expect_equal(reversed$.sentiment, -original$.sentiment)

    sentopics_labels(model) <- list(sentiment = c("bad", "flat", "good"))
    sentopics_labels(model) <- NULL
    expect_identical(model$vocabulary, vocabulary)
    expect_identical(sentopics_labels(model, flat = FALSE), labels)
    expect_identical(suppressMessages(sentopics_sentiment(model)), original)

    external <- c(0.25, -0.5)
    suppressMessages(sentopics_sentiment(model) <- external)
    sentopics_labels(model) <- list(sentiment = c("bad", "flat", "good"))
    sentopics_labels(model) <- NULL
    expect_identical(model$tokens$.sentiment, external)
  }
})

test_that("merging topics keeps custom sentiment labels", {
  model <- rJST(ECB_press_conferences_tokens[1:3], K = 3, lexicon = LoughranMcDonald)
  labels <- c("bad", "flat", "good")
  sentopics_labels(model) <- list(sentiment = labels)
  merged <- merge_topics(model, list(A = 1:2, B = 3))
  expect_identical(sentopics_labels(merged, flat = FALSE)$sentiment, labels)
})

test_that("rJST reserves the _scaled suffix on merged and inherited topics", {
  toks <- tokens(c("one two", "two three", "three four"))
  model <- rJST(toks, K = 3)
  expect_error(merge_topics(model, list(A = 1:2, A_scaled = 3)), "_scaled")

  lda <- fit(LDA(toks, K = 2), 1, displayProgress = FALSE)
  sentopics_labels(lda) <- list(topic = c("A", "A_scaled"))
  expect_error(rJST(lda), "_scaled")
})

test_that("topic labels must be unique when assigned or merged", {
  toks <- tokens(c("one two", "two three", "three four"))
  for (model in list(LDA(toks, K = 3), JST(toks, K = 3), rJST(toks, K = 3))) {
    expect_error(
      sentopics_labels(model) <- list(topic = c("A", "B", "A")),
      "topic labels must be unique"
    )
    if (!inherits(model, "JST")) {
      expect_error(
        merge_topics(model, list(A = 1:2, A = 3)), "topic labels must be unique"
      )
      groups <- stats::setNames(list(1, 2, 3), c("A", "A", NA))
      expect_error(merge_topics(model, groups), "topic labels must be unique")
    }
  }
})

test_that("a lexicon cannot define duplicate sentiment labels", {
  lexicon <- quanteda::dictionary(list(negative = "bad", neutral = "ok", positive = "good"))
  names(lexicon) <- c("negative", "negative", "positive")
  expect_error(
    JST(tokens(c("good", "bad")), K = 2, lexicon = lexicon),
    "sentiment labels must be unique"
  )
})

test_that("label replacement validates the supplied list and dimension", {
  toks <- tokens(c("one two", "two three"))
  for (model in list(JST(toks, K = 2), rJST(toks, K = 2))) {
    expect_error(sentopics_labels(model) <- "wrong", "list")
    expect_error(
      sentopics_labels(model) <- list(sentiment = "one"), "number of sentiments"
    )
    expect_error(
      sentopics_labels(model) <- list(topic = "one"), "number of topics"
    )
    expect_error(
      sentopics_labels(model) <- list(sentiment = c("a", "b", "a")), "unique"
    )
    expect_error(
      sentopics_labels(model) <- list(sentiment = c("a", NA, "c")), "missing"
    )
  }
})

test_that("missing sentiment suggests override only when it can be computed", {
  toks <- tokens(c("good outlook", "bad outlook"))
  toks$.sentiment <- c(1, NA_real_)
  joint <- JST(toks, K = 2, lexicon = LoughranMcDonald)
  for (model in list(LDA(toks, K = 2), joint)) {
    error <- tryCatch(sentopics_sentiment(model), error = conditionMessage)
    expect_match(error, "missing values")
    expect_false(grepl("override", error))
  }
  fitted <- fit(joint, 1, displayProgress = FALSE)
  expect_error(sentopics_sentiment(fitted), "override = TRUE")
})

test_that("low-level sentiment matches the corresponding joint model", {
  for (reverse in c(FALSE, TRUE)) {
    model <- sentopicsmodel(
      ECB_press_conferences_tokens[1:5], lexicon = LoughranMcDonald,
      L1 = if (reverse) 2 else 3, L2 = if (reverse) 3 else 2, reverse = reverse
    )
    model <- fit(model, 2, displayProgress = FALSE)
    joint <- if (reverse) as.rJST(model) else as.JST(model)
    expected <- suppressMessages(sentopics_sentiment(data.table::copy(joint)))
    actual <- suppressMessages(sentopics_sentiment(model))
    expect_identical(actual, expected)
    expect_identical(sentopics_sentiment(model, quiet = TRUE), expected)
    expect_null(fit(model, 1, displayProgress = FALSE)$tokens$.sentiment)
    labels <- c("bad", "flat", "good")
    sentopics_labels(model) <- list(sentiment = labels)
    expect_identical(levels(melt(model)[[attr(model, "Sdim")]]), labels)
  }
})
