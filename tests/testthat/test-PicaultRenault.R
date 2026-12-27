test_that("capitalization and stop words do not prevent Picault-Renault matches", {
  skip_on_cran()
  texts <- c(
    "risks price stability",
    "RISKS TO PRICE STABILITY",
    "Risks To Price Stability",
    paste("risks", c("a", "the", "an", "of", "to"), "price stability")
  )
  scores <- compute_PicaultRenault_scores(quanteda::corpus(texts))
  entry <- PicaultRenault[PicaultRenault$keyword == "risk price stabil", ]
  expected <- c(
    MP = (entry$mp_rest - entry$mp_acco) /
      (entry$mp_rest + entry$mp_neut + entry$mp_acco),
    EC = (entry$ec_posi - entry$ec_nega) /
      (entry$ec_posi + entry$ec_neut + entry$ec_nega)
  )
  expect_equal(
    unname(scores),
    matrix(expected, nrow = length(texts), ncol = 2, byrow = TRUE)
  )
})

test_that("Picault-Renault dfms retain parent documents and segment numbers", {
  skip_on_cran()
  docs <- quanteda::corpus(c(
    first = "Risks to price stability.\n\nUnmatched.",
    second = "Unmatched.\n\nUnmatched.\n\nRisks to price stability."
  ))
  quanteda::docvars(docs, "source") <- c("a", "b")
  paragraphs <- quanteda::corpus_reshape(docs, to = "paragraphs")
  dfms <- compute_PicaultRenault_scores(paragraphs, return_dfm = TRUE)
  scores <- compute_PicaultRenault_scores(paragraphs)

  for (measure in c("MP", "EC")) {
    x <- dfms[[measure]]
    expect_identical(quanteda::docnames(x), quanteda::docnames(paragraphs))
    expect_identical(quanteda::docid(x), quanteda::docid(paragraphs))
    if ("segid" %in% getNamespaceExports("quanteda")) {
      expect_identical(quanteda::segid(x), quanteda::segid(paragraphs))
    }
    expect_identical(quanteda::docvars(x), quanteda::docvars(paragraphs))
    expect_equal(rowSums(as.matrix(x)), scores[, measure])
    expect_equal(unname(scores[1, measure] / 2), unname(scores[5, measure] / 3))
  }
})

test_that("Picault-Renault stop-word removal can be overridden", {
  skip_on_cran()
  text <- quanteda::corpus("risks to price stability")
  filtered <- compute_PicaultRenault_scores(text)
  unfiltered <- compute_PicaultRenault_scores(text, stopwords = character())
  expect_false(isTRUE(all.equal(filtered, unfiltered)))
  expect_equal(unname(unfiltered[, "MP"]), 0.621621621621622)
  expect_equal(compute_PicaultRenault_scores(text, stopwords = "TO"), filtered)

  custom <- quanteda::corpus("risks intervening price stability")
  expect_equal(
    compute_PicaultRenault_scores(custom, stopwords = "intervening"),
    filtered
  )
  dfms <- compute_PicaultRenault_scores(text, return_dfm = TRUE)
  expect_equal(
    as.numeric(rowSums(as.matrix(dfms$MP))),
    unname(filtered[, "MP"])
  )
  expect_equal(
    as.numeric(rowSums(as.matrix(dfms$EC))),
    unname(filtered[, "EC"])
  )
})

test_that("default stop words preserve sentiment-bearing negations", {
  skip_on_cran()
  text <- quanteda::corpus("not constrained")
  expect_equal(
    unname(compute_PicaultRenault_scores(text)),
    matrix(c(-1, 0), nrow = 1)
  )
})
