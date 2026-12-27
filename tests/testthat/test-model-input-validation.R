test_that("models require at least one retained token across documents", {
  empty <- quanteda::tokens(c("", ""))
  padded <- quanteda::tokens_remove(quanteda::tokens("gone"), "gone", padding = TRUE)
  for (constructor in list(LDA, JST, rJST)) {
    expect_error(constructor(empty), "non-padding token")
    expect_error(constructor(padded), "non-padding token")
    mixed <- constructor(quanteda::tokens(c("", "one")), K = 2)
    fitted <- fit(mixed, 1, displayProgress = FALSE)
    expect_length(fitted$za[[1]], 0)
    expect_true(is.finite(stats::logLik(fitted)))
  }

  native <- methods::new(cpp_sentopicsmodel, TRUE)
  expect_error(native$iterate(1L, FALSE, TRUE), "nonempty vocabulary")
})

test_that("a single inner category still requires a positive prior", {
  toks <- quanteda::tokens(c("a", "b"))
  expect_error(JST(toks, K = 1, alpha = 0), "alpha.*strictly positive")
  expect_error(rJST(toks, S = 1, gamma = 0), "gamma.*strictly positive")
  expect_error(sentopicsmodel(toks, L2 = 1, L2prior = 0), "L2prior.*strictly positive")
  lda <- fit(LDA(toks, K = 2), 1, displayProgress = FALSE)
  expect_error(rJST(lda, S = 1, gamma = 0), "gamma.*strictly positive")

  model <- JST(toks, K = 1)
  expect_silent(fit(model, 1, displayProgress = FALSE))
})

test_that("beta needs positive row sums at construction and a nonzero median at rebuild", {
  toks <- quanteda::tokens(c("good nice bad free", "better good"))
  lex <- quanteda::dictionary(list(
    negative = "bad", positive = c("good", "better", "nice")
  ))
  for (constructor in list(JST, rJST)) {
    sparse <- constructor(toks, lexicon = lex, K = 2)
    expect_equal(stats::median(sparse$beta), 0)
    expect_true(all(rowSums(sparse$beta) > 0))
    expect_error(fit(sparse, 1, displayProgress = FALSE), "Unable to rebuild initBeta.")

    model <- constructor(toks, lexicon = lex, K = 2, S = 2)
    fitted <- fit(model, 2, displayProgress = FALSE)
    restarted <- refit(fitted, 1, displayProgress = FALSE)
    expect_identical(restarted$beta, model$beta)
    expect_true(all(is.finite(restarted$phi)))
    phi <- t(matrix(restarted$phi, nrow = ncol(model$beta)))
    expect_equal(rowSums(phi), rep(1, nrow(phi)))
    expect_true(all(phi[model$beta == 0] == 0))
  }

  tiny <- LDA(toks, K = 2, beta = 1e-10)
  expect_error(fit(tiny, 1, displayProgress = FALSE), "Unable to rebuild initBeta.")
  # All words are covered, leaving no support for the neutral category.
  expect_error(rJST(quanteda::tokens("good bad"), lex), "beta.*positive sum")
})

test_that("invalid active priors fail before native model construction", {
  toks <- ECB_press_conferences_tokens[1:5]
  for (value in list(-1, 0, NA_real_, NaN, Inf, numeric())) {
    expect_error(LDA(toks, alpha = value), "alpha.*prior")
    expect_error(LDA(toks, beta = value), "beta.*prior")
    expect_error(JST(toks, gamma = value), "gamma.*prior")
    expect_error(rJST(toks, gamma = value), "gamma.*prior")
  }
  expect_error(LDA(toks, K = 2.5), "L1.*integer")
  expect_error(rJST(toks, S = NA_real_), "L2.*integer")
  expect_error(rJST(toks, alphaCycle = -1), "L1cycle.*integer")
  model <- LDA(toks)
  expect_true(all(model$alpha > 0))
  expect_silent(fit(model, 0, displayProgress = FALSE))
  lex <- rJST(
    quanteda::tokens(c("good bad growth", "good growth")),
    K = 2,
    lexicon = quanteda::dictionary(list(positive = "good", negative = "bad"))
  )
  expect_true(any(lex$beta == 0))
  expect_true(all(lex$beta >= 0))
})

test_that("fit rejects invalid iteration counts for single and multiple chains", {
  model <- LDA(ECB_press_conferences_tokens[1:5])
  chains <- fit(model, 0, nChains = 2, displayProgress = FALSE)
  for (iterations in list(
    -1,
    NA_real_,
    Inf,
    NaN,
    1.5,
    c(1, 2),
    numeric(),
    TRUE
  )) {
    expect_error(
      fit(model, iterations, displayProgress = FALSE),
      "iterations.*integer"
    )
    expect_error(
      fit(chains, iterations, displayProgress = FALSE),
      "iterations.*integer"
    )
  }
  expect_error(fit(model, 1, nChains = 1.5), "nChains.*integer")
  expect_equal(fit(model, 2, displayProgress = FALSE)$it, 2)
})
