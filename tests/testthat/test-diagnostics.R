test_that("prior dimension errors identify the affected parameter and layer", {
  toks <- quanteda::tokens("word")
  expect_error(LDA(toks, alpha = 1:2), "alpha / L1prior")
  expect_error(JST(toks, gamma = 1:2), "gamma / L1prior")
  expect_error(JST(toks, alpha = 1:2), "alpha / L2prior")
  expect_error(rJST(toks, gamma = 1:2), "gamma / L2prior")
})

test_that("discarded updates name the public hyperparameter", {
  toks <- quanteda::tokens("word")
  for (model in list(JST, rJST)) {
    expect_warning(
      fit(model(toks, alphaCycle = 1), 1, displayProgress = FALSE),
      "Invalid alpha hyperparameter update"
    )
    expect_warning(
      fit(model(toks, gammaCycle = 1), 1, displayProgress = FALSE),
      "Invalid gamma hyperparameter update"
    )
  }
})

test_that("invalid topic proportions are reported as such", {
  model <- LDA(quanteda::tokens(c("a b", "b c")), K = 2)
  model <- fit(model, 1, displayProgress = FALSE)
  sentopics_date(model) <- as.Date("2024-01-01") + 0:1
  model$theta[1, ] <- 0
  expect_error(proportion_topics(model, as.xts = FALSE), "topic proportions")
})

test_that("sequential chains are quiet without future.apply", {
  skip_if_not_installed("future")
  old <- future::plan(future::sequential)
  on.exit(future::plan(old))

  # Hide future.apply only from the two fitting methods.
  fit_model <- fit.sentopicsmodel
  fit_chains <- fit.multi_chains
  env <- new.env(parent = environment(fit_model))
  env$requireNamespace <- function(package, ...) {
    package != "future.apply" && requireNamespace(package, ...)
  }
  environment(fit_model) <- environment(fit_chains) <- env

  model <- sentopicsmodel(quanteda::tokens("a b"))
  expect_silent(
    chains <- fit_model(model, 1, nChains = 2, displayProgress = FALSE)
  )
  expect_silent(fit_chains(chains, 1, displayProgress = FALSE))
})

test_that("plain and document-level series skip unused optional packages", {
  skip_if(packageVersion("testthat") < "3.2.0")
  local_mocked_bindings(
    missingSuggets = function(packages) stop("Unexpected check for ", packages),
    .package = "sentopics"
  )
  model <- fit(LDA(ECB_press_conferences_tokens[1:4], K = 2), 1,
               displayProgress = FALSE)
  suppressMessages(sentopics_date(model) <- as.Date("2000-01-01") + 0:3)
  sentopics_sentiment(model) <- 1:4
  expect_s3_class(sentiment_series(model, period = "day", as.xts = FALSE),
                  "data.table")
  for (fn in list(sentiment_breakdown, sentiment_topics, proportion_topics)) {
    expect_s3_class(fn(model, period = "day", as.xts = FALSE), "data.table")
    docs <- fn(model, period = "identity", rolling_window = 2, plot = TRUE)
    expect_identical(docs$.id, names(model$tokens))
  }
})

test_that("plots and chain diagnostics require fitted models", {
  model <- LDA(quanteda::tokens(c("a b", "b c")), K = 2)
  chains <- fit(model, 0, nChains = 3, displayProgress = FALSE)
  expect_error(plot(model), "Estimate the model with fit()", fixed = TRUE)
  for (fn in list(plot, chains_scores, chains_distances)) {
    expect_error(fn(chains), "Estimate all chains with fit()", fixed = TRUE)
    expect_error(fn(chains["missing"]), "Missing chain")
  }
})

test_that("installation hints pass all missing packages as one vector", {
  skip_if(packageVersion("testthat") < "3.2.0")
  model <- fit(LDA(quanteda::tokens("a b")), 1, displayProgress = FALSE)
  local_mocked_bindings(missingSuggets = identity, .package = "sentopics")
  expect_error(
    get_ECB_speeches(compute_sentiment = FALSE),
    'install.packages(c("textcat", "stringr"))', fixed = TRUE
  )
  expect_error(
    plot(model), 'install.packages(c("plotly", "RColorBrewer"))', fixed = TRUE
  )
  expect_error(
    LDAvis(model), 'install.packages(c("LDAvis", "servr"))', fixed = TRUE
  )
  expect_error(sentiment_series(model), 'install.packages("xts")', fixed = TRUE)
  for (fn in list(
    sentiment_series, sentiment_breakdown, sentiment_topics, proportion_topics
  )) {
    expect_error(
      fn(model, rolling_window = 2),
      'install.packages(c("zoo", "xts"))', fixed = TRUE
    )
  }
})
