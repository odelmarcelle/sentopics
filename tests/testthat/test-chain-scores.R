test_that("chain subsets preserve dimensions, order and distance labels", {
  chains <- fit(LDA(ECB_press_conferences_tokens[1:10], K = 2), 3,
    nChains = 3, seed = 42, displayProgress = FALSE)
  names(chains) <- c("first", "second", "third")
  expect_identical(chains[], chains)
  expect_error(chains[, 1])
  expect_identical(attr(chains[-1], "nChains"), 2L)
  expect_identical(attr(chains[c(TRUE, FALSE, TRUE)], "nChains"), 2L)
  expect_error(chains_distances(chains["missing"]))
  expect_error(chains_distances(chains[4]))
  for (method in c("euclidean", "cosine", "hellinger", "naiveEuclidean",
                   "minMax", "invariantEuclidean")) {
    d <- chains_distances(chains, method)
    expect_identical(dimnames(d), list(names(chains), names(chains)))
    for (i in list(-1, c(TRUE, FALSE, TRUE), c("third", "first"), 2)) {
      expect_equal(chains_distances(chains[i], method), d[i, i, drop = FALSE])
    }
    for (i in list(-1, c(TRUE, FALSE, TRUE))) {
      legacy <- chains[i]
      attr(legacy, "nChains") <- length(i) # Older subsets stored the index length.
      expect_equal(chains_distances(legacy, method), d[i, i])
    }
  }
  expect_identical(dim(chains_distances(chains[0])), c(0L, 0L))
})

test_that("chain scores preserve chain names and order in a data.table", {
  model <- fit(LDA(ECB_press_conferences_tokens[1:10], K = 2), 3,
    nChains = 2, seed = 42, displayProgress = FALSE)
  selected <- model[2:1]
  names(selected) <- c("second", "first")
  scores <- chains_scores(selected, nWords = 4, window = "boolean")

  expect_s3_class(scores, "data.table")
  expect_named(scores, c("chain", "logLikelihood", "max_logLikelihood", "C_NPMI", "C_V"))
  expect_identical(scores$chain, names(selected))
  expect_true(all(vapply(scores[, -1], is.numeric, logical(1))))
  expect_equal(scores$logLikelihood, summary(selected)$chains$logLik)
  expected_max <- vapply(as.list(selected), function(x) max(x$logLikelihood), numeric(1))
  expect_equal(scores$max_logLikelihood, unname(expected_max))

  single <- chains_scores(selected[2], nWords = 4, window = "boolean")
  expect_equal(single, scores[2, ])
  unnamed <- chains_scores(unname(model), nWords = 4, window = "boolean")
  expect_identical(unnamed$chain, names(model))
  expect_error(chains_scores(model[0]), "No chains to score")
})

test_that("chain scores use each coherence metric's default window", {
  if (requireNamespace("future", quietly = TRUE)) {
    old_plan <- future::plan(future::sequential)
    on.exit(future::plan(old_plan), add = TRUE)
  }
  tokens <- quanteda::as.tokens(list(
    first = c("alpha", rep("beta", 20), "gamma", rep("delta", 110)),
    second = c("alpha", "gamma", rep("delta", 110), "beta"),
    third = rep(c("beta", "delta"), 70)
  ))
  model <- fit(LDA(tokens, K = 2), 2, nChains = 2, seed = 123,
    displayProgress = FALSE)
  chains <- as.list(model)

  for (window in list(NULL, 5, "boolean")) {
    scores <- if (is.null(window)) chains_scores(model, nWords = 4) else
      chains_scores(model, nWords = 4, window = window)
    for (method in c("C_NPMI", "C_V")) {
      expected <- vapply(chains, function(chain) {
        mean(coherence(chain, nWords = 4, method = method, window = window))
      }, numeric(1))
      expect_equal(scores[[method]], unname(expected))
    }
  }
  expect_false(isTRUE(all.equal(
    coherence(chains[[1]], nWords = 4, method = "C_NPMI", window = 10),
    coherence(chains[[1]], nWords = 4, method = "C_NPMI", window = 110)
  )))
})
