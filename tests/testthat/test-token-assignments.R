test_that("LDA assignments follow the stored tokens and omit padding", {
  toks <- tokens(c(a = "one skip two", b = "skip", c = "two two one"))
  toks <- quanteda::tokens_remove(toks, "skip", padding = TRUE)
  model <- LDA(toks, K = 2)
  for (x in list(model, fit(model, 3, seed = 42, displayProgress = FALSE))) {
    a <- token_assignments(x)
    expect_s3_class(a, "data.table")
    expect_named(a, c(".id", ".position", "word", "topic"))
    expect_identical(a$.id, c("a", "a", "c", "c", "c"))
    expect_identical(a$.position, c(1L, 3L, 1L, 2L, 3L))
    expect_identical(a$word, c("one", "two", "two", "two", "one"))
    expect_equal(as.integer(a$topic), unlist(x$za, use.names = FALSE))
  }
})

test_that("JST and rJST assignments agree with word counts and lexicon matches", {
  toks <- tokens(c(a = "good outlook", b = "not good", c = "bad outlook"))
  for (constructor in list(JST, rJST)) {
    x <- constructor(toks, K = 2, lexicon = LoughranMcDonald)
    x <- fit(x, 3, seed = 42, displayProgress = FALSE)
    sentopics_labels(x) <- list(topic = c("A", "B"))
    a <- token_assignments(x)
    expect_named(a, c(".id", ".position", "word", "topic", "sentiment", "lexicon"))
    expect_identical(a$.id, rep(names(tokens(x)), c(2L, 1L, 2L)))
    expect_identical(a$.position, c(1L, 2L, 1L, 1L, 2L))
    expect_identical(levels(a$topic), c("A", "B"))
    expect_identical(a$word, c("good", "outlook", "#NEGATOR#__good", "bad", "outlook"))
    expect_identical(as.character(a$lexicon), c("positive", NA, "negative", "negative", NA))

    freq <- top_words(x, nWords = 4, method = "frequency")
    counts <- table(a$word, a$topic, a$sentiment)
    index <- cbind(freq$word, as.character(freq$topic), as.character(freq$sentiment))
    expect_equal(as.integer(counts[index]), freq$value)
  }
})

test_that("low-level assignments preserve layer order in both directions", {
  for (reverse in c(TRUE, FALSE)) {
    x <- sentopicsmodel(ECB_press_conferences_tokens[1:3], L1 = 2, L2 = 3,
                        reverse = reverse)
    x <- fit(x, 2, seed = 42, displayProgress = FALSE)
    a <- token_assignments(x)
    expect_named(a, c(".id", ".position", "word", "L1", "L2", "lexicon"))
    expect_true(all(is.na(a$lexicon)))
    expect_equal((as.integer(a$L1) - 1L) * 3L + as.integer(a$L2),
                 unlist(x$za, use.names = FALSE))
  }
})

test_that("a single category keeps its label when the other layer is renamed", {
  toks <- ECB_press_conferences_tokens[1:3]
  x <- rJST(toks, K = 2, S = 1)
  sentopics_labels(x) <- list(topic = c("A", "B"))
  expect_identical(levels(token_assignments(x)$sentiment), "sent1")
  x <- JST(toks, K = 1)
  sentopics_labels(x) <- list(sentiment = c("bad", "flat", "good"))
  expect_identical(levels(token_assignments(x)$topic), "topic1")
})
