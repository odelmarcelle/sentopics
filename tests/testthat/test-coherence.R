context("Tests for coherence metrics")

test_that("C_NPMI uses the top words for each topic and sentiment pair", {
  model <- sentopicsmodel(quanteda::tokens("a b c"), L1 = 2, L2 = 2)
  model <- fit(model, 1, displayProgress = FALSE)
  model$phi[] <- c(.6, .3, .1, .6, .1, .3, .1, .6, .3, .3, .6, .1)
  npmi <- matrix(c(1, .2, -.4, .2, 1, .5, -.4, .5, 1), 3,
                 dimnames = list(1:3, 1:3))
  scores <- coherence(model, 2, "C_NPMI", NPMIs = npmi)
  expect_equal(unname(scores), matrix(c(.2, .5, -.4, .2), 2))
})

test_that("C_V uses only the top words as context dimensions", {
  model <- fit(LDA(quanteda::tokens("a b c d"), K = 2), 1, displayProgress = FALSE)
  model$phi[,] <- c(.4, .3, .2, .1, .1, .4, .3, .2)
  npmi <- matrix(c(
    1, .2, -.4, .8,
    .2, 1, .3, .5,
    -.4, .3, 1, -.1,
    .8, .5, -.1, 1
  ), 4, dimnames = list(1:4, 1:4))
  expected <- vapply(list(1:3, 2:4), function(idx) {
    context <- npmi[idx, idx]
    center <- colMeans(context)
    mean(apply(context, 1, function(v) {
      sum(v * center) / sqrt(sum(v^2) * sum(center^2))
    }))
  }, numeric(1))
  expect_equal(unname(coherence(model, 3, "C_V", NPMIs = npmi)), expected)

  npmi[1, 2] <- npmi[2, 1] <- -1
  expect_equal(unname(coherence(model, 2, "C_V", NPMIs = npmi)[1]), 0)
})

toks <- ECB_press_conferences_tokens[
  quanteda::ntoken(ECB_press_conferences_tokens) >= 110
]
dfm <- quanteda::dfm(toks, tolower = FALSE)
dfm <- quanteda::dfm_trim(dfm, min_termfreq = 2)
dfm <- quanteda::dfm_remove(dfm, quanteda::stopwords("en"))
toks <- quanteda::tokens_keep(toks, colnames(dfm), padding = TRUE)
sentopicsmodel <- sentopicsmodel(toks, lexicon = LoughranMcDonald)
sentopicsmodel <- fit(sentopicsmodel, 100, displayProgress = FALSE)


test_that("basic metrics works", {
  expect_silent(coherence(sentopicsmodel))
  expect_error(coherence(sentopicsmodel, 1))
  expect_error(coherence(sentopicsmodel, "C_V"))
  expect_silent(res <- coherence(sentopicsmodel, method = "C_V"))
  expect_false(anyNA(res))
  expect_silent(res <- coherence(sentopicsmodel, method = "C_NPMI"))
  expect_false(anyNA(res))
  # expect_silent(res <- coherence(sentopicsmodel, method = "topics"))
  # expect_false(anyNA(res))
  # expect_silent(res <- coherence(sentopicsmodel, method = "topicsScaled"))
  # expect_false(anyNA(res))
  # expect_silent(res <- coherence(sentopicsmodel, method = "CLexicon"))
  # expect_false(anyNA(res[c(1,3), ]))
  # expect_silent(res <- coherence(sentopicsmodel, method = "CLexiconScaled"))
  # expect_false(anyNA(res[c(1,3), ]))
  # expect_silent(res <- coherence(sentopicsmodel, method = "CLexiconScaledNPMI"))
  # expect_false(anyNA(res[c(1,3), ]))
  # expect_silent(res <- coherence(sentopicsmodel, method = "hierarchyTopics"))
  # expect_false(anyNA(res))
})

LDA <- LDA(toks)
LDA <- fit(LDA, 100, displayProgress = FALSE)

JST <- JST(toks)
JST <- fit(JST, 100, displayProgress = FALSE)

rJST <- rJST(toks)
rJST <- fit(rJST, 100, displayProgress = FALSE)

test_that("other models works", {
  expect_silent(res <- coherence(LDA))
  expect_false(anyNA(res))
  expect_silent(res <- coherence(JST))
  expect_false(anyNA(res))
  expect_identical(dim(res), as.integer(c(JST$S, JST$K)))
  expect_identical(rownames(res), paste0("sentiment", seq_len(JST$S)))
  expect_identical(colnames(res), paste0("topic", seq_len(JST$K)))
  expect_silent(res <- coherence(rJST))
  expect_false(anyNA(res))
  expect_identical(dim(res), as.integer(c(rJST$K, rJST$S)))
  expect_identical(rownames(res), paste0("topic", seq_len(rJST$K)))
  expect_identical(colnames(res), paste0("sentiment", seq_len(rJST$S)))

  # expect_identical(coherence(rJST), coherence.sentopicsmodel(rJST))
  expect_length(coherence(LDA), 5)
})
