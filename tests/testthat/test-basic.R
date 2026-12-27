context("Basic tests")
toks <- ECB_press_conferences_tokens[1:20]
sentopicsmodel <- sentopicsmodel(toks, lex = LoughranMcDonald)


test_that("creating a sentopicsmodel works", {
  expect_true(check_integrity(sentopicsmodel, fast = FALSE))
  expect_s3_class(sentopicsmodel, "sentopicsmodel")
  expect_output(print(sentopicsmodel), "Not yet fitted.")
})

sentopicsmodel <- fit(sentopicsmodel, 5, displayProgress = FALSE)

test_that("fitting a sentopicsmodel works", {
  expect_true(check_integrity(sentopicsmodel, fast = FALSE))
  expect_s3_class(sentopicsmodel, "sentopicsmodel")
  expect_length(sentopicsmodel$logLikelihood, 5)
  expect_equal(sentopicsmodel$it, 5)
  expect_true(all(c("L1post", "L2post", "phi") %in% names(sentopicsmodel)))
})

test_that("docvars returns all document variables or the requested field", {
  expect_identical(docvars(sentopicsmodel), docvars(toks))
  expect_identical(docvars(sentopicsmodel, field = ".date"), docvars(toks, ".date"))
})

test_that("tokens returns the stored tokens and forwards processing options", {
  for (model in list(sentopicsmodel, LDA(toks), JST(toks), rJST(toks))) {
    expect_identical(quanteda::tokens(model), model$tokens)
  }
  expect_identical(
    tokens(sentopicsmodel, include_docvars = FALSE),
    tokens(sentopicsmodel$tokens, include_docvars = FALSE)
  )
})

test_that("only matches in different lexicon categories are ambiguous", {
  lexicon <- quanteda::dictionary(list(
    negative = c("bad", "both"),
    positive = c("good*", "good", "both")
  ))
  input <- tokens("good goodness bad both none")
  for (constructor in list(JST, rJST)) {
    vocab <- constructor(input, lexicon = lexicon)$vocabulary
    labels <- as.character(vocab$lexicon[match(input[[1]], vocab$word)])
    expect_identical(labels, c("positive", "positive", "negative", NA, NA))
  }
})

test_that("tokens preserves lexicon compounds when initializing a new model", {
  input <- tokens(c(d1 = "not good for growth", d2 = "good outlook"))
  jst <- JST(input, lexicon = LoughranMcDonald)
  expect_true("#NEGATOR#__good" %in% tokens(jst)[[1]])
  expect_identical(tokens(LDA(tokens(jst))), tokens(jst))
})

test_that("refit with zero iterations reinitializes the model", {
  expect_silent(res <- refit(sentopicsmodel, iterations = 0, seed = 42))
  expect_equal(res$it, 0)
  expect_null(res$L1post)
  expect_null(res$L2post)
  expect_null(res$phi)
  expect_false(isTRUE(all.equal(sentopicsmodel$za, res$za)))
  expect_length(res$logLikelihood, 0)
  expect_identical(refit(sentopicsmodel, 0, seed = 42)$za, res$za)
  expect_equal(fit(res, 5, displayProgress = FALSE)$it, 5)
})

test_that("future::reset reinitializes a model with a deprecation warning", {
  skip_if_not_installed("future", "1.40.0")
  expect_false("reset" %in% getNamespaceExports("sentopics"))
  model <- fit(LDA(toks, K = 2), 3, displayProgress = FALSE)
  expect_warning(
    restarted <- future::reset(model),
    "refit\\(model, iterations = 0\\)"
  )
  expect_equal(restarted$it, 0)
  expect_equal(fit(restarted, 2, displayProgress = FALSE)$it, 2)
  expect_equal(model$it, 3)
})

test_that("refit starts a new reproducible run for each model class", {
  for (constructor in list(LDA, JST, rJST)) {
    model <- fit(constructor(toks, K = 2), 5, displayProgress = FALSE)
    original <- data.table::copy(model$za)
    restarted <- refit(model, 3, seed = 42, displayProgress = FALSE)
    expect_identical(class(restarted), class(model))
    expect_equal(restarted$it, 3)
    expect_length(restarted$logLikelihood, 3)
    expect_identical(model$za, original)
    initial <- refit(model, 0, seed = 42)
    expect_identical(fit(initial, 3, displayProgress = FALSE)$za, restarted$za)
  }
})

test_that("refit reinitializes every chain reproducibly", {
  model <- fit(LDA(toks, K = 2), 3, displayProgress = FALSE)
  chains <- refit(model, 0, nChains = 2, seed = 42)
  repeated <- refit(model, 0, nChains = 2, seed = 42)
  expect_s3_class(chains, "multi_chains")
  expect_false(identical(chains[[1]]$za, chains[[2]]$za))
  for (i in 1:2) {
    expect_s3_class(chains[[i]], "LDA")
    expect_equal(chains[[i]]$it, 0)
    expect_false(identical(chains[[i]]$za, model$za))
    expect_identical(chains[[i]]$za, repeated[[i]]$za)
  }
})

test_that("print and plot methods work", {
  expect_output(
    print(sentopicsmodel),
    "A sentopicsmodel topic model with 5 topics and 3 sentiments. Currently fitted by 5 Gibbs sampling iterations."
  )
})

test_that("output functions works", {
  expect_silent(tops <- top_words(sentopicsmodel, output = "matrix"))
  expect_type(tops, "character")
  expect_false(anyNA(tops))
  txts <- getTexts(sentopicsmodel, topic = "l1-1", "negative")
  expect_length(txts, 3)
  expect_type(unlist(txts), "character")
})

test_that("top_words subset works", {
  expect_silent(
    tops <- top_words(sentopicsmodel, output = "matrix", subset = topic %in% 1)
  )
  expect_equal(dim(tops), c(10L, 3L))
  expect_silent(
    tops <- top_words(
      sentopicsmodel,
      output = "matrix",
      subset = topic %in% 1 & sentiment == 3L
    )
  )
  expect_equal(dim(tops), c(10L, 1L))
  expect_silent(
    tops <- top_words(
      sentopicsmodel,
      output = "matrix",
      subset = topic %in% 1 & sentiment == 9L
    )
  )
  expect_equal(dim(tops), c(10L, 0L))
})


test_that("top_words methods works", {
  expect_silent(tops <- top_words(sentopicsmodel, method = "probability"))
  expect_true(all(is.finite(tops$value)))
  expect_output(print(tops), "probability")

  expect_silent(tops <- top_words(sentopicsmodel, method = "term-score"))
  expect_true(all(is.finite(tops$value)))
  expect_output(print(tops), "term-score")

  expect_silent(tops <- top_words(sentopicsmodel, method = "FREX"))
  expect_true(all(is.finite(tops$value)))
  expect_output(print(tops), "FREX")
})

test_that("hyperparameter update cycles update the correct priors", {
  skip_on_cran()
  set.seed(1)
  initial <- sentopicsmodel(
    toks,
    L1 = 5,
    L2 = 3,
    L1prior = 1,
    L2prior = 5,
    L1cycle = 1,
    L2cycle = 1
  )
  fitted <- fit(initial, 5, displayProgress = FALSE)

  expect_equal(dim(fitted$L1prior), c(5L, 1L))
  expect_equal(dim(fitted$L2prior), c(15L, 1L))
  expect_true(all(is.finite(fitted$L1prior)))
  expect_true(all(fitted$L1prior > 0))
  expect_true(all(is.finite(fitted$L2prior)))
  expect_true(all(fitted$L2prior > 0))
  expect_gt(max(abs(fitted$L1prior - initial$L1prior)), 0)
  expect_gt(max(abs(fitted$L2prior - initial$L2prior)), 0)

  ## Exercise the LDA-specific iteration path as well.
  initial_lda <- sentopicsmodel(
    toks,
    L1 = 5,
    L2 = 1,
    L1prior = 1,
    L1cycle = 1
  )
  fitted_lda <- fit(initial_lda, 5, displayProgress = FALSE)
  expect_equal(dim(fitted_lda$L1prior), c(5L, 1L))
  expect_gt(max(abs(fitted_lda$L1prior - initial_lda$L1prior)), 0)
})

# Independent fixed-point calculation from the final document counts.
estimate_prior <- function(counts) {
  prior <- rep(1, nrow(counts))
  totals <- colSums(counts)
  for (i in seq_len(3000)) {
    numerator <- rowSums(digamma(counts + prior) - digamma(prior))
    denominator <- sum(digamma(totals + sum(prior)) - digamma(sum(prior)))
    updated <- prior * numerator / denominator
    if (max(abs(updated - prior)) <= 1e-6) return(updated)
    prior <- updated
  }
  stop("Reference prior estimation did not converge.")
}

test_that("both prior updates use each document exactly once", {
  for (n in c(17, 100, 199)) {
    for (constructor in list(JST, rJST)) {
      set.seed(123)
      model <- constructor(
        ECB_press_conferences_tokens[seq_len(n)], K = 2, S = 2,
        alpha = 1, gamma = 1, alphaCycle = 5, gammaCycle = 5
      )
      # Only the last iteration updates priors, so the input priors are ones.
      x <- as.sentopicsmodel(fit(model, 5, displayProgress = FALSE))
      zd <- vapply(x$za, tabulate, integer(4), nbins = 4)
      first <- zd[1:2, ]
      second <- zd[3:4, ]
      outer <- rbind(colSums(first), colSums(second))
      expect_equal(c(x$L1prior), estimate_prior(outer), tolerance = 1e-6)
      expect_equal(
        c(x$L2prior), c(estimate_prior(first), estimate_prior(second)),
        tolerance = 1e-6
      )
    }
  }
})

### TODO: add test for utils functions such as computeTheta()
