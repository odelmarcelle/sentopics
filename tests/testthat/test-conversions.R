# These tests compare converted outputs with their source models, so the
# source fits only need valid posteriors rather than statistical convergence.
test_that("from STM", {
  skip_if_not_installed("stm")
  skip_if_not_installed("tm")
  library("stm")
  temp <- textProcessor(
    documents = gadarian$open.ended.response,
    metadata = gadarian,
    verbose = FALSE
  )
  out <- prepDocuments(temp$documents, temp$vocab, temp$meta, verbose = FALSE)
  # set.seed(02138)
  stm <- stm(
    out$documents,
    out$vocab,
    3,
    verbose = FALSE,
    prevalence = ~ treatment + s(pid_rep),
    data = out$meta,
    max.em.its = 2
  )

  lda <- as.LDA(stm, out$documents)

  expect_true(check_integrity(lda))
  expect_silent(sentopics::top_words(lda))

  # check top words
  expect_identical(
    unname(sentopics::top_words(
      lda,
      7,
      out = "matrix",
      method = "probability"
    )),
    t(labelTopics(stm)$prob)
  )

  # check top documents
  expect_identical(
    unname(apply(lda$theta, 2, function(x) head(order(-x)))),
    apply(stm$theta, 2, function(x) head(order(-x)))
  )

  expect_error(fit(lda), "Not possible for approximated")
  expect_error(refit(lda), "Not possible for approximated")
  expect_error(merge_topics(lda, as.list(1:3)), "Not possible for approximated")
  expect_error(rJST(lda), "Not possible for approximated")
  expect_error(token_assignments(lda), "Token assignments are unavailable")

  expect_silent(sentopics_sentiment(lda) <- rnorm(length(lda$tokens)))
  expect_error(
    sentopics_labels(lda) <- list(topic = 1:3),
    "Not possible for approximated"
  )
})


test_that("from lda", {
  skip_if_not_installed("lda")
  library("lda")
  K <- 5 ## Num clusters
  data("cora.documents")
  data("cora.vocab")
  cora.documents <- cora.documents[1:100]
  lda <- lda.collapsed.gibbs.sampler(
    cora.documents,
    K, ## Num clusters
    cora.vocab,
    20, ## Num iterations (only conversion is tested)
    0.1,
    0.1
  )

  LDA <- as.LDA_lda(lda, cora.documents, alpha = .1, eta = .1)

  expect_equal(unname(lda$topics), rebuild_zw(as.sentopicsmodel(LDA)))
  expect_equal(unname(lda$document_sums), rebuild_zd(as.sentopicsmodel(LDA)))
  expect_equal(as.integer(token_assignments(LDA)$topic), unlist(LDA$za, use.names = FALSE))
  expect_equal(median(LDA$alpha), 0.1)
  expect_equal(median(LDA$beta), 0.1)

  # check top words
  topics <- lda$topics[, order(colnames(lda$topics))] # force correct order
  expect_equal(
    top.topic.words(topics),
    sentopics::top_words(LDA, method = "frequency", 20, output = "matrix"),
    check.attributes = FALSE
  )

  # check top documents
  expect_identical(
    unname(apply(LDA$theta, 2, function(x) head(order(-x), 20))),
    top.topic.documents(lda$document_sums)
  )
})


test_that("from topicmodels", {
  skip_if_not_installed("topicmodels")
  library("topicmodels")
  data("AssociatedPress", package = "topicmodels")
  AssociatedPress <- AssociatedPress[1:100, ]
  lda <- topicmodels::LDA(
    AssociatedPress,
    method = "Gibbs",
    control = list(alpha = 0.1, iter = 20),
    k = 5
  )

  LDA <- as.LDA(lda, docs = AssociatedPress)
  expect_true(is.finite(stats::logLik(LDA)))
  expect_equal(as.integer(token_assignments(LDA)$topic), lda@z)
  expect_output(print(summary(LDA)), "^Model: LDA")

  # check posterior
  expect_equal(unname(LDA$phi[order(LDA$vocabulary$word), ]), exp(t(lda@beta)))
  expect_equal(unname(LDA$theta), lda@gamma)

  # check top words
  expect_equal(
    topicmodels::terms(lda, k = 10),
    sentopics::top_words(LDA, output = "matrix"),
    check.attributes = FALSE
  )

  vem <- topicmodels::LDA(
    AssociatedPress,
    method = "VEM",
    control = list(
      alpha = 0.1,
      var = list(iter.max = 10, tol = 0.01),
      em = list(iter.max = 10, tol = 0.01)
    ),
    k = 5
  )

  LDA <- as.LDA(vem, docs = AssociatedPress)
  for (model in list(LDA, as.sentopicsmodel(LDA))) {
    output <- capture.output(print(model, extended = TRUE))
    expect_match(output[1], "Imported")
    expect_false(any(grepl("Gibbs|^fit |^logLik ", output)))
    expect_true(any(grepl("^summary ", output)))
  }
  expect_true(is.na(stats::logLik(LDA)))
  expect_error(token_assignments(LDA), "Token assignments are unavailable")
  s <- summary(LDA)
  expect_true(s$approximate)
  expect_output(print(s), "^! This model was imported into sentopics")
  expect_identical(coef(LDA)$theta, LDA$theta)

  # check posterior
  expect_equal(unname(LDA$phi[order(LDA$vocabulary$word), ]), exp(t(vem@beta)))
  expect_equal(unname(LDA$theta), vem@gamma)

  # check top words
  expect_equal(
    topicmodels::terms(vem, k = 10),
    sentopics::top_words(LDA, output = "matrix", method = "probability"),
    check.attributes = FALSE
  )
})


test_that("from seededlda", {
  skip_if_not_installed("seededlda")
  library("seededlda")
  dfm <- quanteda::dfm(ecb_test_tokens())
  lda <- textmodel_lda(
    dfm,
    k = 6,
    max_iter = 100
  )
  LDA <- as.LDA(lda)

  expect_true(check_integrity(LDA))
  expect_silent(sentopics::top_words(LDA))

  # check top words
  lda$phi <- lda$phi[, order(colnames(lda$phi))] # force correct order
  expect_identical(
    sentopics::top_words(LDA, output = "matrix", method = "probability"),
    seededlda::terms(lda)
  )

  # check top documents
  expect_equal(
    apply(LDA$theta, 2, function(x) head(order(-x))),
    apply(lda$theta, 2, function(x) head(order(-x))),
    check.attributes = FALSE
  )

  dict <- quanteda::dictionary(list(
    inflation = c("inflation", "price", "hicp"),
    council = c("governing_council", "staff", "ecb"),
    credit = c("credit", "bank", "loan"),
    growth = c("growth", "development", "increase"),
    `monetary policy` = c("monetary_policy", "monetary", "interest_rate")
  ))
  slda <- textmodel_seededlda(
    dfm,
    dict,
    residual = TRUE,
    max_iter = 100
  )
  LDA <- as.LDA(slda)

  expect_true(check_integrity(LDA))
  expect_silent(sentopics::top_words(LDA))

  # check top words
  slda$phi <- slda$phi[, order(colnames(slda$phi))] # force correct order
  expect_identical(
    sentopics::top_words(LDA, output = "matrix", method = "probability"),
    seededlda::terms(slda)
  )

  # check top documents
  expect_equal(
    apply(LDA$theta, 2, function(x) head(order(-x))),
    apply(slda$theta, 2, function(x) head(order(-x))),
    check.attributes = FALSE
  )

  colnames(slda$theta)[2] <- colnames(slda$theta)[1]
  expect_error(as.LDA(slda), "topic labels must be unique")
})


test_that("from keyATM", {
  skip_if_not_installed("keyATM")
  library("keyATM")
  library("quanteda")

  data(keyATM_data_bills)
  bills_keywords <- keyATM_data_bills$keywords
  bills_dfm <- keyATM_data_bills$doc_dfm # quanteda dfm object
  keyATM_docs <- keyATM_read(bills_dfm)

  # keyATM Base
  out <- keyATM(
    docs = keyATM_docs,
    model = "base",
    no_keyword_topics = 5,
    keywords = bills_keywords,
    options = list(iterations = 20)
  )
  LDA <- as.LDA(out, keyATM_docs)

  expect_true(check_integrity(LDA))
  expect_silent(sentopics::top_words(LDA))

  # check top words
  out$phi <- out$phi[, order(colnames(out$phi))] # force correct order
  expect_identical(
    sentopics::top_words(LDA, output = "matrix", method = "probability"),
    as.matrix(keyATM::top_words(out, show_keyword = FALSE))
  )

  # check top documents
  expect_equal(
    apply(LDA$theta, 2, function(x) head(order(-x))),
    apply(out$theta, 2, function(x) head(order(-x))),
    check.attributes = FALSE
  )

  colnames(out$theta)[2] <- colnames(out$theta)[1]
  expect_error(as.LDA(out, keyATM_docs), "topic labels must be unique")
})

test_that("LDAvis", {
  skip_if_not_installed("LDAvis")
  skip_if_not_installed("servr")

  lda <- LDA(ECB_press_conferences_tokens)
  lda <- fit(lda, 10, displayProgress = FALSE)
  if (interactive()) {
    expect_message(LDAvis(lda), "To stop the server,")
  } else {
    expect_silent(LDAvis(lda))
  }
  servr::daemon_stop()
})
