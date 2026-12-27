context("Test utils")

test_that("virtualDocuments works", {
  toks <- ECB_press_conferences_tokens[1:10]
  expect_warning(vD <- virtualDocuments(toks, window = 1000), "Some documents")
  expect_identical(as.list(vD), as.list(toks))
  expect_silent(vD <- virtualDocuments(toks, window = 5))
  expect_equal(names(toks), unique(gsub("\\..*", "", names(vD))))
  expect_true(all(lengths(vD) == 5))
  expect_silent(vD <- virtualDocuments(toks, window = "boolean"))
  expect_identical(vD, toks)
})

test_that("as.tokens.dfm works", {
  ## quanteda (>= 4.5.0) no longer compacts the type table when subsetting, so
  ## `[1:10]` retains phantom types from the parent object. Reconstructing from
  ## a dfm always yields compacted tokens, so recompile the reference to make
  ## the round-trip comparison meaningful.
  toks <- recompileTypes(ECB_press_conferences_tokens[1:10])
  dfm <- quanteda::dfm(toks, tolower = FALSE)
  expect_silent(LDA <- LDA(dfm))
  expect_silent(JST <- JST(dfm))
  expect_silent(rJST <- rJST(dfm))
  expect_silent(sentopicsmodel <- sentopicsmodel(dfm))
  expect_identical(as.tokens(dfm, tokens = toks), toks)

  dfm <- quanteda::dfm(ECB_press_conferences_tokens)
  toks <- as.tokens.dfm(dfm)
  expect_identical(nrow(dfm), length(toks))
  expect_identical(colnames(dfm), quanteda::types(toks))
  expect_equal(
    unname(quanteda::rowSums(dfm)),
    unname(quanteda::ntoken(toks))
  )

  toks <- tokens(c(
    "This text will be broken down into pieces with the `tokens` function",
    "The function was re-exported from the quanteda package."
  ))

  dfm <- quanteda::dfm(toks)
  dfm <- quanteda::dfm_remove(dfm, quanteda::stopwords("en"))
  dfm <- quanteda::dfm_trim(dfm, max_termfreq = 1)

  toks_recomposed <- as.tokens(dfm, tokens = toks)
  toks_processed <-
    quanteda::tokens_remove(
      toks,
      c(quanteda::stopwords("en"), "function", "`"),
      padding = TRUE
    )

  expect_identical(toks_recomposed, toks_processed)
})


test_that("as.tokens.dfm matches documents by name and features literally", {
  toks <- quanteda::as.tokens(list(
    first = c("*", "word", "?"), second = c("a", "b", "c"), third = c("?", "x")
  ))
  toks$group <- 1:3
  selected <- quanteda::dfm(toks)[c(3, 1), ]
  expect_silent(restored <- as.tokens(selected, tokens = toks))
  expect_identical(as.list(restored), as.list(toks[c(3, 1)]))
  expect_identical(restored$group, c(3L, 1L))

  literal <- selected[, c("*", "?")]
  expect_identical(
    as.list(as.tokens(literal, tokens = toks, padding = FALSE)),
    list(third = "?", first = c("*", "?"))
  )
  expect_error(as.tokens(selected, tokens = toks[1:2]), "dfm documents")
})

test_that("as.tokens.dfm uses positions when document names are unavailable", {
  toks <- quanteda::as.tokens(list(b = c("red", "blue"), a = "green"))
  dfm <- quanteda::dfm(toks)
  unnamed_dfm <- dfm
  unnamed_toks <- toks
  quanteda::docnames(unnamed_dfm) <- NULL
  quanteda::docnames(unnamed_toks) <- NULL

  expect_identical(as.list(as.tokens(unnamed_dfm, tokens = toks)), as.list(toks))
  expect_identical(as.list(as.tokens(dfm, tokens = unnamed_toks)), as.list(toks))
  expect_identical(as.list(as.tokens(unnamed_dfm, tokens = unnamed_toks)),
    as.list(unnamed_toks))
  expect_error(as.tokens(unnamed_dfm, tokens = toks[1]), "same number of documents")
  expect_error(as.tokens(dfm[1, ], tokens = unnamed_toks), "same number of documents")
})

test_that("melt works", {
  toks <- ECB_press_conferences_tokens[1:10]
  model <- sentopicsmodel(toks)
  expect_error(melt.sentopicsmodel(model), "Nothing to melt")
  model <- fit(model, 10, displayProgress = FALSE)
  melt.sentopicsmodel(model, include_docvars = TRUE)
})

test_that("sunburst works", {
  skip_if_not_installed("plotly")
  toks <- ECB_press_conferences_tokens[1:10]
  model <- sentopicsmodel(toks)
  model <- fit(model, 10, displayProgress = FALSE)
  expect_silent(p <- plot(model))
  expect_s3_class(p, "plotly")
  expect_silent(print(p))
})
2


test_that("R likelihood works", {
  toks <- ECB_press_conferences_tokens[1:10]
  model <- sentopicsmodel(toks)
  model <- fit(model, 10, displayProgress = FALSE)
  logLik <- c(
    tail(model$logLikelihood, 1L),
    sapply(attr(model$logLikelihood, "components"), tail, 1L)
  )
  RlogLik <- multLikelihood(model)
  expect_equivalent(logLik, RlogLik[, 1])

  JST <- fit(JST(toks), displayProgress = FALSE)
  logLik <- c(
    tail(JST$logLikelihood, 1L),
    sapply(attr(JST$logLikelihood, "components"), tail, 1L)
  )
  RlogLik <- multLikelihood(JST)
  expect_equivalent(logLik, RlogLik[, 1])
})


test_that("recompile & reset works", {
  toks <- ECB_press_conferences_tokens[1:100]
  model <- JST(toks, lex = LoughranMcDonald)
  model$vocabulary[!is.na(lexicon)]
  model$vocabulary[word == "crisis"]
  model <- fit(model, 10, displayProgress = FALSE)
  expect_true(all(model$phi["crisis", , -1] == 0))
  expect_true(all(model$phi["crisis", , 1] > 0))

  model$vocabulary[word == "crisis", lexicon := NA]
  idx <- model$vocabulary[word == "crisis", index]
  expect_warning(
    model2 <- recompileVocabulary(model),
    "The model will be reset"
  )
  expect_silent(model2 <- recompileVocabulary(model2))
  expect_true(all(model2$beta[, idx] > 0))
  model2 <- fit(model2, 10, displayProgress = FALSE)
  expect_equal(model2$it, 10)
  expect_true(all(model2$phi["crisis", , ] > 0))
})

test_that("fit0 doesn't alter anything", {
  toks <- ECB_press_conferences_tokens[1:2]
  model <- LDA(toks)
  expect_identical(model, fit(model, 0, displayProgress = FALSE))
  model <- fit(model, 2, displayProgress = FALSE, computeLikelihood = FALSE)
  expect_identical(model, fit(model, 0, displayProgress = FALSE))
  model <- fit(model, 2, displayProgress = FALSE)
  expect_identical(model, fit(model, 0, displayProgress = FALSE))
})

test_that("unevaluated likelihoods are recorded as missing", {
  models <- list(
    LDA(ECB_press_conferences_tokens[1:2], K = 2),
    rJST(ECB_press_conferences_tokens[1:2], K = 2, S = 2)
  )

  for (model in models) {
    model <- fit(
      model,
      2,
      displayProgress = FALSE,
      computeLikelihood = FALSE
    )
    components <- attr(model$logLikelihood, "components")

    expect_length(model$logLikelihood, 2)
    expect_true(all(is.na(model$logLikelihood)))
    expect_true(all(vapply(components, function(x) all(is.na(x)), logical(1))))

    model <- fit(model, 1, displayProgress = FALSE)
    expect_true(all(is.na(model$logLikelihood[1:2])))
    expect_true(is.finite(model$logLikelihood[3]))
  }
})

test_that("sampling errors restore R-backed indices", {
  model <- as.sentopicsmodel(LDA(ECB_press_conferences_tokens[1:2], K = 2))
  base <- core(model)
  base$cleaned[[1]][1] <- nrow(model$vocabulary) + 1L
  tokens_before <- lapply(base$cleaned, function(x) x + 0L)
  assignments_before <- lapply(model$za, function(x) x + 0L)
  cpp_model <- rebuild_cppModel(model, base)

  expect_error(cpp_model$iterate(1, FALSE, TRUE))
  expect_identical(base$cleaned, tokens_before)
  expect_identical(model$za, assignments_before)
})

test_that("rebuild errors restore R-backed indices", {
  int_tokens <- list(c(1L, 2L))
  assignments <- list(c(1L, 3L))
  tokens_before <- lapply(int_tokens, function(x) x + 0L)
  assignments_before <- lapply(assignments, function(x) x + 0L)

  expect_error(wrapper_cpp_rebuild_zw(int_tokens, assignments, 2L, 2L))
  expect_identical(int_tokens, tokens_before)
  expect_identical(assignments, assignments_before)

  assignments <- list(c(1L, 3L))
  assignments_before <- lapply(assignments, function(x) x + 0L)

  expect_error(wrapper_cpp_rebuild_zd(assignments, 2L))
  expect_identical(assignments, assignments_before)
})

test_that("rebuild rejects inconsistent token and assignment dimensions", {
  model <- rJST(ECB_press_conferences_tokens[1:3], K = 2, S = 2)

  short_list <- model
  short_list$za <- short_list$za[-1]
  expect_error(
    fit(short_list, 1, displayProgress = FALSE),
    "document count.*za"
  )

  short_document <- model
  short_document$za[[1]] <- short_document$za[[1]][-1]
  expect_error(
    fit(short_document, 1, displayProgress = FALSE),
    "same length"
  )
})

test_that("merge_topics works", {
  toks <- ECB_press_conferences_tokens[1:50]
  EC <- ecb_test_sentiment(toks)
  model <- LDA(toks)
  sentopics_sentiment(model) <- EC[names(model$tokens)]
  merged <- merge_topics(model, as.list(1:5))
  sentopics_labels(merged)
  sentopics_labels(merged) <- NULL
  expect_identical(merged, model)

  model <- fit(model, 2, displayProgress = FALSE)
  merged <- merge_topics(model, as.list(1:5))
  sentopics_labels(merged)
  sentopics_labels(merged) <- NULL
  expect_identical(merged, model)

  merged <- merge_topics(model, list(1:4, 5))
  top_words(merged)
  skip_if_not_installed("plotly")
  plot(merged)
  sentiment_series(model, period = "day")
  sentiment_breakdown(merged, period = "day")
  sentiment_topics(merged, period = "day")
  proportion_topics(merged, period = "day")

  toks <- ECB_press_conferences_tokens[1:50]
  model <- rJST(toks, lexicon = LoughranMcDonald)
  merged <- merge_topics(model, as.list(1:5))
  sentopics_labels(merged)
  sentopics_labels(merged) <- NULL
  expect_identical(merged, model)

  model <- fit(model, 2, displayProgress = FALSE)
  merged <- merge_topics(model, as.list(1:5))
  sentopics_labels(merged)
  sentopics_labels(merged) <- NULL
  expect_identical(merged, model)

  sentopics_sentiment(model) <- NULL
  sentopics_sentiment(model, override = TRUE)
  merged <- merge_topics(model, list(1:4, 5))
  sentopics_sentiment(model)
  top_words(merged)
  plot(merged)
  sentiment_series(merged, period = "day")
  sentiment_breakdown(merged, period = "day")
  sentiment_topics(merged, period = "day")
  proportion_topics(merged, period = "day")
})

test_that("merge_topics rejects out-of-range topic indices", {
  model <- LDA(ECB_press_conferences_tokens[1:50], K = 5)

  expect_error(
    merge_topics(model, list(1:2, c(3, 4, 99))),
    "out of range"
  )
})

test_that("rebuild counts from posterior works", {
  rjst <- rJST(ECB_press_conferences_tokens)
  rjst <- fit(rjst, 10, displayProgress = FALSE)
  rjst <- as.sentopicsmodel(rjst)
  expect_equal(rebuild_zd_from_posterior(rjst), rebuild_zd(rjst))
  expect_equal(rebuild_zw_from_posterior(rjst), rebuild_zw(rjst))

  lda <- LDA(ECB_press_conferences_tokens)
  lda <- fit(lda, 10, displayProgress = FALSE)
  lda <- as.sentopicsmodel(lda)
  expect_equal(rebuild_zd_from_posterior(lda), rebuild_zd(lda))
  expect_equal(rebuild_zw_from_posterior(lda), rebuild_zw(lda))
})
