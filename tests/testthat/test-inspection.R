test_that("logLik reports the current collapsed joint for all three models", {
  toks <- ECB_press_conferences_tokens[1:12]
  for (model in list(LDA(toks, K = 2), JST(toks, K = 2), rJST(toks, K = 2))) {
    expect_true(is.na(logLik(model)))
    x <- fit(model, 3, seed = 42, displayProgress = FALSE)
    score <- logLik(x)
    expect_s3_class(score, "logLik")
    expect_identical(attr(score, "df"), NA_integer_)
    expect_identical(attr(score, "nobs"), length(toks))
    expect_identical(as.numeric(score), as.numeric(tail(x$logLikelihood, 1)))

    untracked <- fit(model, 3, seed = 42, computeLikelihood = FALSE, displayProgress = FALSE)
    expect_equal(logLik(untracked), score, tolerance = 1e-10)

    resumed <- fit(x, 1, computeLikelihood = FALSE, displayProgress = FALSE)
    expect_identical(as.numeric(logLik(resumed)), multLikelihood(resumed)[1, 1])
    expect_true(is.na(resumed$logLikelihood[4]))
  }
})

test_that("a single second-layer category contributes zero log-likelihood", {
  toks <- ECB_press_conferences_tokens[1:12]
  for (gamma in c(0.1, 1)) {
    x <- fit(rJST(toks, K = 2, S = 1, gamma = gamma), 2, displayProgress = FALSE)
    components <- attr(x$logLikelihood, "components")
    expect_identical(as.numeric(components$logLikelihoodL2), c(0, 0))
    expect_identical(multLikelihood(x)["L2", ], c(logLik = 0, logLik2 = 0))
    expect_true(all(is.finite(x$logLikelihood)))
  }
})

test_that("a change of model clears old scores and preserves iteration numbering", {
  model <- fit(LDA(ECB_press_conferences_tokens[1:12], K = 3), 3,
               seed = 42, displayProgress = FALSE)
  joint <- fit(rJST(model), 1, displayProgress = FALSE)
  groups <- list(1:2, 3)
  for (x in list(merge_topics(model, groups), rJST(model), merge_topics(joint, groups))) {
    expect_length(x$logLikelihood, x$it)
    expect_true(all(is.na(x$logLikelihood)))
    components <- attr(x$logLikelihood, "components")
    expect_true(all(is.na(unlist(components))))
    expect_identical(as.numeric(logLik(x)), multLikelihood(x)[1, 1])
    expect_true(is.finite(summary(x)$logLik))

    resumed <- fit(x, 1, displayProgress = FALSE)
    expect_true(all(is.na(resumed$logLikelihood[seq_len(x$it)])))
    expect_true(is.finite(resumed$logLikelihood[x$it + 1]))
  }
  expect_true(all(is.finite(model$logLikelihood)))
  expect_identical(merge_topics(model, list(3, 1, 2))$logLikelihood, model$logLikelihood)
})

test_that("multi-chain summaries include unrecorded log likelihoods", {
  model <- JST(ECB_press_conferences_tokens[1:12], K = 2)
  chains <- fit(model, 3, nChains = 2, seed = 42, computeLikelihood = FALSE,
                displayProgress = FALSE)
  expected <- c(logLik(chains[[1]]), logLik(chains[[2]]))
  expect_true(all(is.finite(expected)))
  expect_equal(summary(chains)$chains$logLik, expected)
})

test_that("coef preserves the fitted distributions, dimension order and labels", {
  toks <- ECB_press_conferences_tokens[1:12]
  for (model in list(LDA(toks, K = 2), JST(toks, K = 2), rJST(toks, K = 2))) {
    expect_error(coef(model), "fit")
    x <- fit(model, 3, displayProgress = FALSE)
    sentopics_labels(x) <- list(topic = c("A", "B"))
    cf <- coef(x)
    expect_identical(dimnames(cf$theta)$.id, names(toks))
    expect_identical(dimnames(cf$phi)$topic, c("A", "B"))
    expect_identical(cf$theta, x$theta)
    expect_identical(cf$phi, x$phi)
    if (inherits(x, "LDA")) {
      expect_named(cf, c("theta", "phi"))
    } else {
      expect_named(cf, c("theta", "phi", "pi"))
      expect_identical(dimnames(cf$pi)$.id, names(toks))
      expect_identical(cf$pi, x$pi)
    }
  }
})

test_that("coef preserves the layer order and labels of low-level models", {
  toks <- ECB_press_conferences_tokens[1:12]
  for (reverse in c(FALSE, TRUE)) {
    model <- sentopicsmodel(toks, L1 = 2, L2 = 3, reverse = reverse)
    expect_error(coef(model), "fit")
    x <- fit(model, 2, displayProgress = FALSE)
    expect_identical(coef(x), x[c("L1post", "L2post", "phi")])
  }
})

test_that("coef distinguishes a single-sentiment rJST from its low-level representation", {
  model <- rJST(ECB_press_conferences_tokens[1:12], K = 2, S = 1)
  x <- fit(model, 2, displayProgress = FALSE)
  cf <- coef(x)
  expect_equal(dim(cf$pi), c(1, 2, 12))
  expect_equal(dim(cf$phi), c(nrow(x$vocabulary), 1, 2))
  raw <- as.sentopicsmodel(x)
  expect_identical(coef(raw), raw[c("L1post", "L2post", "phi")])
})

test_that("coef retains the word dimension for a one-word vocabulary", {
  model <- LDA(quanteda::tokens(c("word", "word word")), K = 2)
  x <- fit(model, 2, displayProgress = FALSE)
  expect_equal(dim(coef(x)$phi), c(1, 2))
})

test_that("summaries distinguish unfitted and fitted models and retain small vocabularies", {
  model <- LDA(quanteda::tokens(c("word", "word word")), K = 2)
  fresh <- summary(model)
  expect_s3_class(fresh, "summary.sentopicsmodel")
  expect_false(fresh$fitted)
  expect_null(fresh$top_words)
  expect_output(print(fresh), "Status: Unfitted")

  x <- fit(model, 2, displayProgress = FALSE)
  s <- summary(x)
  expect_true(s$fitted)
  expect_identical(s$model, "LDA")
  expect_equal(c(s$documents, s$tokens, s$vocabulary, s$K), c(2, 3, 1, 2))
  expect_named(s$priors, c("alpha", "beta"))
  expect_equal(s$logLik, as.numeric(logLik(x)))
  expect_equal(s$top_words$word, c("word", "word"))
  expect_output(print(s), "Documents: 2  Tokens: 3  Vocabulary size: 1")
  expect_output(expect_invisible(print(s)), "Collapsed joint log-likelihood: ")
})

test_that("sentopicsmodel summaries keep the original layer order and prior names", {
  toks <- ECB_press_conferences_tokens[1:12]
  for (reverse in c(TRUE, FALSE)) {
    model <- sentopicsmodel(toks, L1 = 3, L2 = 2, L1prior = 1:3, L2prior = 4:5,
                            reverse = reverse)
    s <- summary(model)
    expect_equal(s$priors, list(L1prior = c(1, 3), L2prior = c(4, 5), beta = c(.01, .01)))
    chains <- fit(model, 2, nChains = 2, seed = 42, displayProgress = FALSE)
    for (x in list(s, summary(chains[[1]]), summary(chains))) {
      expect_equal(c(x$L1, x$L2), c(3, 2))
      expect_identical(x$reverse, reverse)
      expect_output(print(x), paste("L1: 3  L2: 2  Reverse:", reverse))
    }
  }
})

test_that("multi-chain summaries respect chain selection and shared inputs", {
  toks <- ECB_press_conferences_tokens[1:12]
  x <- fit(JST(toks, K = 2, S = 3), 3, nChains = 2, seed = 42, displayProgress = FALSE)
  selected <- x[2:1]
  s <- summary(selected)
  expect_s3_class(s, "summary.multi_chains")
  expect_identical(s$model, "JST")
  expect_equal(c(s$nChains, s$K, s$S, s$documents), c(2, 2, 3, length(toks)))
  expect_equal(s$chains$chain, names(selected))
  expect_equal(s$chains$iterations, c(3, 3))
  expect_equal(s$chains$logLik, c(logLik(x[[2]]), logLik(x[[1]])))
  expect_equal(summary(x[2])$nChains, 1)
  expect_identical(summary(unname(x))$chains, summary(x)$chains)
  expect_error(summary(x[0]), "No chains")
  expect_error(summary(x["missing"]), "Missing chain")
  expect_error(summary(x[c(1, 3)]), "Missing chain")
  expect_output(print(s), "Model: JST  Topics: 2  Sentiments: 3")
  expect_output(print(s), "Chains: 2")
  expect_output(expect_invisible(print(s)), "chain2")
})

test_that("model summaries retain the original top words and group them only for printing", {
  x <- fit(rJST(ECB_press_conferences_tokens[1:12], K = 2), 3, displayProgress = FALSE)
  sentopics_labels(x) <- list(topic = c("A", "B"))
  words <- top_words(x, 5, method = "probability")
  s <- summary(x)
  expect_identical(s$top_words, words)
  expect_output(print(s), paste(words$word[1:5], collapse = ", "), fixed = TRUE)
  expect_output(print(s), "A +sent1 +5 +[[:alnum:]]", width = 40)
  expect_identical(s$top_words, words)
})

test_that("top word plots use the extracted scores and selected facets", {
  skip_if_not_installed("ggplot2")
  toks <- ECB_press_conferences_tokens[1:12]
  x <- fit(JST(toks, K = 2), 3, displayProgress = FALSE)
  words <- top_words(x, 3, subset = topic == 2)
  p <- plot(words)
  built <- ggplot2::ggplot_build(p)
  expect_equal(length(built$data), 2)
  expect_equal(built$data[[1]]$y, words$overall)
  expect_equal(built$data[[2]]$y, words$value)
  expect_equal(as.character(built$layout$layout$label), paste0("sent", 1:3, "_topic2"))
  expect_equal(p$data, plot_top_words(x, 3, subset = topic == 2)$data)
  lda <- fit(LDA(toks, K = 2), 3, displayProgress = FALSE)
  expect_equal(length(plot(top_words(lda, 3, "probability"))$layers), 1)
})
