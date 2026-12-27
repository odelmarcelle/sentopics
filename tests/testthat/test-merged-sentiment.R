test_that("rJST merging recomputes sentiment from pooled counts and priors", {
  set.seed(813)
  model <- fit(
    rJST(
      ECB_press_conferences_tokens[1:5],
      K = 4,
      lexicon = LoughranMcDonald,
      gamma = c(.01, 10, .01)
    ),
    10,
    displayProgress = FALSE
  )
  before <- suppressMessages(sentopics_sentiment(model))$.sentiment
  original <- data.table::copy(model)
  groups <- list(A = 1:2, B = 3:4)
  merged <- suppressMessages(merge_topics(model, groups))
  expect_identical(model, original)
  expect_equal(
    unname(merged$theta),
    unname(cbind(
      A = rowSums(model$theta[, 1:2]),
      B = rowSums(model$theta[, 3:4])
    ))
  )
  counts <- rebuild_zd(as.sentopicsmodel(model))
  for (b in seq_along(groups)) {
    rows <- unlist(lapply(groups[[b]], function(k) {
      (k - 1) * model$S + seq_len(model$S)
    }))
    prior <- rowSums(matrix(model$gamma[rows, 1], nrow = model$S))
    pooled <- vapply(
      seq_along(model$tokens),
      function(d) {
        rowSums(matrix(counts[rows, d], nrow = model$S))
      },
      numeric(model$S)
    )
    expected <- sweep(pooled + prior, 2, colSums(pooled) + sum(prior), "/")
    expect_equal(unname(merged$pi[, b, ]), unname(expected))
    expect_equal(merged$gamma[(b - 1) * model$S + seq_len(model$S), 1], prior)
  }
  after <- suppressMessages(sentopics_sentiment(merged))$.sentiment
  expect_gt(max(abs(after - before)), 1e-8)
  expect_equal(fit(merged, 0, displayProgress = FALSE)$pi, merged$pi)
})

test_that("merging a chain or zero-iteration fit refreshes scores with the cached method", {
  toks <- ECB_press_conferences_tokens[1:8]
  toks$.date <- as.Date("2000-01-01") + 0:7
  chains <- fit(
    rJST(toks, K = 3, lexicon = LoughranMcDonald),
    3, nChains = 2, seed = 111, displayProgress = FALSE
  )
  first <- chains[[1]]
  suppressMessages(sentopics_sentiment(first, method = "proportionalPol"))
  invisible(sentiment_series(first, period = "day", as.xts = FALSE))
  original <- data.table::copy(docvars(chains[[1]]))
  groups <- list(A = 1:2, B = 3)
  unchanged <- fit(chains[[1]], 0, displayProgress = FALSE)

  for (model in list(first, chains[[1]], unchanged)) {
    merged <- suppressMessages(merge_topics(model, groups))
    positive <- t(merged$pi["positive", , ])
    negative <- t(merged$pi["negative", , ])
    expected <- (positive - negative) / (positive + negative)
    scores <- docvars(merged)
    expect_setequal(
      grep("^\\.s", names(scores), value = TRUE),
      c(".sentiment", ".s_A", ".s_B")
    )
    expect_equal(unname(as.matrix(scores[c(".s_A", ".s_B")])), unname(expected))
    expect_equal(scores$.sentiment, unname(rowSums(merged$theta * expected)))
  }
  expect_identical(docvars(chains[[1]]), original)

  suppressMessages(sentopics_sentiment(unchanged) <- 1:8)
  expect_identical(merge_topics(unchanged, groups)$tokens$.sentiment, 1:8)
})
