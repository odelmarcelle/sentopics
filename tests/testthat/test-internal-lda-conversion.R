test_that("as.LDA rejects sentiment layers instead of relabelling them", {
  toks <- ECB_press_conferences_tokens[1:5]
  for (K in c(2, 3)) {
    model <- JST(toks, K = K, S = 3)
    expect_error(as.LDA(model), "does not collapse sentiment layers")
    model <- fit(model, 1, displayProgress = FALSE)
    expect_error(as.LDA(model), "does not collapse sentiment layers")
  }
  expect_error(as.LDA(rJST(toks, K = 2)), "does not collapse")
  chains <- fit(JST(toks, K = 2), 1, nChains = 2, displayProgress = FALSE)
  expect_error(as.LDA(chains), "does not collapse")
  expect_s3_class(chains[[1]], "JST")
})

test_that("as.LDA retains valid LDA and internal single-layer conversions", {
  model <- fit(
    LDA(ECB_press_conferences_tokens[1:5], K = 2),
    1,
    displayProgress = FALSE
  )
  expect_identical(as.LDA(model), model)
  restored <- as.LDA(as.sentopicsmodel(model))
  expect_equal(restored$theta, model$theta)
  expect_equal(restored$phi, model$phi)
  expect_equal(restored$za, model$za)
  chains <- fit(model, 0, nChains = 2, displayProgress = FALSE)
  expect_equal(as.LDA(chains)[[1]]$theta, chains[[1]]$theta)
})

test_that("as.LDA drops only the single sentiment label", {
  model <- fit(rJST(ECB_press_conferences_tokens[1:5], K = 2, S = 1),
    2, displayProgress = FALSE)
  sentopics_labels(model) <- list(topic = c("A", "B"), sentiment = "sole")
  lda <- as.LDA(model)
  expect_identical(sentopics_labels(lda), c("A", "B"))
  expect_identical(sentopics_labels(lda, flat = FALSE), list(topic = c("A", "B")))
  expect_identical(lda$theta, model$theta)
  expect_identical(sentopics_labels(rJST(lda), flat = FALSE)$topic, c("A", "B"))
})

test_that("joint model conversions preserve the layer order", {
  toks <- ECB_press_conferences_tokens[1:5]
  for (model in list(JST(toks, K = 2, S = 2), rJST(toks, K = 2, S = 2))) {
    same <- if (inherits(model, "JST")) as.JST else as.rJST
    other <- if (inherits(model, "JST")) as.rJST else as.JST
    fitted <- fit(model, 2, displayProgress = FALSE)
    chains <- fit(model, 2, nChains = 2, displayProgress = FALSE)
    for (x in list(model, fitted, chains)) {
      expect_identical(same(x), x)
      expect_identical(same(as.sentopicsmodel(x)), x)
      expect_error(other(x), "first layer")
      expect_error(other(as.sentopicsmodel(x)), "first layer")
    }
  }
  lda <- fit(LDA(toks, K = 2), 2, displayProgress = FALSE)
  expect_error(as.JST(lda), "first layer")
  expect_identical(as.rJST(lda)$theta, lda$theta)

  sentopics_labels(lda) <- list(topic = c("A_scaled", "B"))
  chains <- fit(lda, 0, nChains = 2, displayProgress = FALSE)
  for (x in list(lda, as.sentopicsmodel(lda), chains)) {
    expect_error(as.rJST(x), "_scaled")
  }
})
