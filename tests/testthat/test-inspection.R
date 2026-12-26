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
  for (gamma in c(0, 1)) {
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

    resumed <- fit(x, 1, displayProgress = FALSE)
    expect_true(all(is.na(resumed$logLikelihood[seq_len(x$it)])))
    expect_true(is.finite(resumed$logLikelihood[x$it + 1]))
  }
  expect_true(all(is.finite(model$logLikelihood)))
  expect_identical(merge_topics(model, list(3, 1, 2))$logLikelihood, model$logLikelihood)
})

test_that("coef preserves the fitted distributions, dimension order and labels", {
  toks <- ECB_press_conferences_tokens[1:12]
  for (model in list(LDA(toks, K = 2), JST(toks, K = 2), rJST(toks, K = 2))) {
    expect_error(coef(model), "fit")
    x <- fit(model, 3, displayProgress = FALSE)
    sentopics_labels(x) <- list(topic = c("A", "B"))
    cf <- coef(x)
    expect_identical(dimnames(cf$theta)$doc_id, names(toks))
    expect_identical(dimnames(cf$phi)$topic, c("A", "B"))
    expect_identical(cf$theta, x$theta)
    expect_identical(cf$phi, x$phi)
    if (inherits(x, "LDA")) {
      expect_named(cf, c("theta", "phi"))
    } else {
      expect_named(cf, c("theta", "phi", "pi"))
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
