#' Create a latent Dirichlet allocation model
#'
#' @description This function initializes a Latent Dirichlet Allocation model.
#'
#' @references Blei, D.M., Ng, A.Y. and Jordan, M.I. (2003). [Latent Dirichlet
#'   Allocation](http://www.cs.columbia.edu/~blei/papers/BleiNgJordan2003.pdf).
#'   *Journal of Machine Learning Research*, 3, 993--1022.
#'
#' @inherit sentopicsmodel params author note
#' @inheritParams rJST
#' @return `r roxygen_sentopicsmodel_return("LDA")`
#' @export
#' @family topic models
#' @seealso Fitting a model: \code{\link[=fit.sentopicsmodel]{fit()}}, extracting
#'   top words: [top_words()]
#' @examples
#' \donttest{# creating a model
#' LDA(ECB_press_conferences_tokens, K = 5, alpha = 0.1, beta = 0.01)
#'
#' # estimating an LDA model
#' lda <- LDA(ECB_press_conferences_tokens)
#' lda <- fit(lda, 100)}
LDA <- function(x, K = 5, alpha = 1, beta = 0.01) {
  as.LDA(sentopicsmodel(
    x,
    lexicon = NULL,
    L1 = K,
    L2 = 1,
    L1prior = alpha,
    beta = beta
  ))
}

#' Create a reverse joint sentiment/topic model
#'
#' @description This function initializes a Reverse Joint Sentiment/Topic model.
#'
#' @references Lin, C. and He, Y. (2009). [Joint sentiment/topic model for
#' sentiment analysis](https://dl.acm.org/doi/10.1145/1645953.1646003). In *Proceedings
#' of the 18th ACM conference on Information and knowledge management*,
#' 375--384.
#'
#' Lin, C., He, Y., Everson, R. and Ruger, S. (2012). Weakly Supervised Joint
#' Sentiment-Topic Detection from Text.
#' *IEEE Transactions on Knowledge and Data Engineering*, 24(6), 1134--1145.
#' \doi{10.1109/TKDE.2011.48}.
#'
#' @inherit sentopicsmodel params author note
#'
#' @param x tokens object containing the texts or a fitted [LDA()] model.
#' @param K the number of topics
#' @param S the number of sentiments
#' @param alpha Dirichlet prior on the topic proportions of each document.
#' @param gamma Dirichlet prior on the sentiment proportions of each document
#'   conditional on topic.
#' @param alphaCycle integer specifying the cycle size between two updates of
#'   the hyperparameter alpha
#' @param gammaCycle integer specifying the cycle size between two updates of
#'   the hyperparameter gamma
#' @param ... additional arguments passed to the selected method
#'
#' @return `r roxygen_sentopicsmodel_return("rJST")`
#'
#' @export
#' @seealso Fitting a model: \code{\link[=fit.sentopicsmodel]{fit()}}, extracting
#'   top words: [top_words()]
#' @family topic models
#' @examples
#' \donttest{# simple rJST model
#' rJST(ECB_press_conferences_tokens)
#'
#' # estimating a rJST model including lexicon
#' rjst <- rJST(ECB_press_conferences_tokens, lexicon = LoughranMcDonald)
#' rjst <- fit(rjst, 100)
#'
#' # from an LDA model:
#' lda <- LDA(ECB_press_conferences_tokens)
#' lda <- fit(lda, 100)
#'
#' # creating a rJST model out of it
#' rjst <- rJST(lda, lexicon = LoughranMcDonald)
#' # topic proportions remain identical
#' identical(coef(lda)$theta, coef(rjst)$theta)
#' # model should be iterated to estimate sentiment proportions
#' rjst <- fit(rjst, 100)}
rJST <- function(x, ...) {
  UseMethod("rJST")
}
#' @rdname rJST
#' @export
rJST.default <- function(
  x,
  lexicon = NULL,
  K = 5,
  S = 3,
  alpha = 1,
  gamma = 5,
  beta = 0.01,
  alphaCycle = 0,
  gammaCycle = 0,
  ...
) {
  as.rJST(sentopicsmodel(
    x,
    lexicon,
    K,
    S,
    alpha,
    gamma,
    beta,
    alphaCycle,
    gammaCycle
  ))
}
#' @rdname rJST
#' @details The `rJST.LDA` method enables the transition from a previously
#'   estimated [LDA] model to a sentiment-aware `rJST` model. The function
#'   retains the previously estimated topics and assigns sentiment according to
#'   the lexicon or at random for words outside the lexicon.
#'   The new model retains the iteration count of the initial [LDA] model.
#'
#'   The lexicon must preserve the fitted LDA model's token sequence and
#'   vocabulary order. Valence shifters can compound words (for example,
#'   `not good`) and therefore change that sequence. Such a transition is
#'   rejected because the existing topic assignments no longer identify the
#'   same words. In that case, initialize `rJST()` directly from the original
#'   tokens with the lexicon and fit the new model.
#' @export
rJST.LDA <- function(x, lexicon = NULL, S = 3, gamma = 5, ...) {
  check_model_count(S, "S", 1)
  check_model_prior(gamma, "gamma")
  if (x$it < 1) {
    stop("Requires an estimated LDA model.")
  }
  if (isTRUE(attr(x, "approx"))) {
    stop("Not possible for approximated models")
  }
  check_rJST_topic_labels(colnames(x$theta))
  x <- as.sentopicsmodel(x)
  x$L2 <- as.numeric(S)

  if (length(gamma) == 1L) {
    gamma <- matrix(gamma, x$L1 * x$L2, 1)
  }
  if (length(gamma) == x$L2) {
    gamma <- matrix(rep(gamma, times = x$L1), x$L1 * x$L2, 1)
  }

  if (length(gamma) != x$L1 * x$L2) {
    stop("Incorrect prior dimension. Please check input gamma.")
  }

  dim(gamma) <- c(x$L1 * x$L2, 1)
  x$L2prior <- gamma

  vocabulary <- makeVocabulary(x$tokens, lexicon, S)
  if (
    !identical(cleanPadding(x$tokens), cleanPadding(vocabulary$toks)) ||
      !identical(x$vocabulary$word, vocabulary$vocabulary$word)
  ) {
    stop(
      "The lexicon changes the fitted LDA token sequence or vocabulary. ",
      "Existing topic assignments cannot be retained. Initialize rJST() ",
      "from the original tokens with this lexicon and fit the new model.",
      call. = FALSE
    )
  }
  x$tokens <- vocabulary$toks
  x$vocabulary <- vocabulary$vocabulary

  reAssignZa <- as.integer(seq(x$L1) * S - 1)
  # x$za <- lapply(x$za, function(x) reAssignZa[x])

  clean <- cleanPadding(x$tokens)
  for (i in seq_along(x$za)) {
    for (j in seq_along(x$za[[i]])) {
      clean[[i]][j]
      x$za[[i]][j]
      set <- as.integer((x$za[[i]][j] - 1) * S + (1:S))
      if (is.na(x$vocabulary$lexicon[clean[[i]][j]])) {
        x$za[[i]][j] <- set[sample.int(S, 1L)]
      } else {
        x$za[[i]][j] <- set[as.integer(x$vocabulary$lexicon[clean[[i]][j]])]
      }
    }
  }

  beta <- matrix(0, x$L1 * x$L2, ncol(x$beta))
  for (i in 1:(x$L1 * x$L2)) {
    beta[i, ] <- x$beta[(i - 1) %/% x$L2 + 1, ]
  }
  for (i in 1:nrow(x$vocabulary)) {
    if (!is.na(x$vocabulary$lexicon[i])) {
      zero <- setdiff(1:x$L2, as.integer(x$vocabulary$lexicon[i]))
      zeros <- c(sapply(
        zero,
        function(j) j + (1:x$L1 - 1) * x$L2,
        USE.NAMES = FALSE
      ))
      beta[zeros, i] <- 0
    }
  }
  x$beta <- beta
  if (x$it > 0) {
    x$phi <- array(
      1 / nrow(x$vocabulary),
      dim = c(nrow(x$vocabulary), x$L2, x$L1)
    )
  }
  if (x$it > 0 & !is.null(x$L2post)) {
    x$L2post <- array(1 / x$L2, dim = c(x$L2, x$L1, length(x$tokens)))
  }

  stopifnot(check_integrity(x))
  x$logLikelihood <- empty_likelihood_trace(x$it)
  x <- fit(x, 0, displayProgress = FALSE)

  as.rJST(x)
}

#' Create a joint sentiment/topic model
#'
#' @description This function initializes a Joint Sentiment/Topic model.
#'
#' @references Lin, C. and He, Y. (2009). [Joint sentiment/topic model for
#' sentiment analysis](https://dl.acm.org/doi/10.1145/1645953.1646003). In *Proceedings
#' of the 18th ACM conference on Information and knowledge management*,
#' 375--384.
#'
#' Lin, C., He, Y., Everson, R. and Ruger, S. (2012). Weakly Supervised Joint
#' Sentiment-Topic Detection from Text.
#' *IEEE Transactions on Knowledge and Data Engineering*, 24(6), 1134--1145.
#' \doi{10.1109/TKDE.2011.48}.
#'
#' @inherit sentopicsmodel params author note
#' @inheritParams rJST
#' @param gamma Dirichlet prior on the sentiment proportions of each document.
#' @param alpha Dirichlet prior on the topic proportions of each document
#'   conditional on sentiment.
#' @return `r roxygen_sentopicsmodel_return("JST")`
#' @export
#' @seealso Fitting a model: \code{\link[=fit.sentopicsmodel]{fit()}},
#'   extracting top words: [top_words()]
#' @family topic models
#' @examples
#' \donttest{# creating a JST model
#' JST(ECB_press_conferences_tokens)
#'
#' # estimating a JST model including a lexicon
#' jst <- JST(ECB_press_conferences_tokens, lexicon = LoughranMcDonald)
#' jst <- fit(jst, 100)}
JST <- function(
  x,
  lexicon = NULL,
  S = 3,
  K = 5,
  gamma = 1,
  alpha = 5,
  beta = 0.01,
  gammaCycle = 0,
  alphaCycle = 0
) {
  as.JST(sentopicsmodel(
    x,
    lexicon,
    S,
    K,
    gamma,
    alpha,
    beta,
    gammaCycle,
    alphaCycle,
    reverse = FALSE
  ))
}


#' Create a sentopics model
#'
#' @author Olivier Delmarcelle
#'
#' @description The set of functions [LDA()], [JST()], [rJST()] and
#'   [sentopicsmodel()] are all wrappers to a unified C++ routine and attempt to
#'   replicate their corresponding model. This function is the lower level
#'   wrapper to the C++ routine.
#'
#'
#' @param x tokens object containing the texts. A coercion will be attempted if `x` is not a tokens object.
#' @param L1 the number of labels in the first document mixture layer
#' @param L2 the number of labels in the second document mixture layer
#' @param L1prior the first layer hyperparameter of document mixtures
#' @param L2prior the second layer hyperparameter of document mixtures
#' @param beta the hyperparameter of vocabulary distribution
#' @param L1cycle integer specifying the cycle size between two updates of the hyperparameter L1prior
#' @param L2cycle integer specifying the cycle size between two updates of the hyperparameter L2prior
#' @param lexicon a `quanteda` dictionary with positive and negative categories.
#'   Optional valence shifters require the corresponding words and their
#'   neighboring polarity words to remain in `x`; see [LoughranMcDonald].
#' @param reverse indicates on which dimension should `lexicon` apply. When
#'  `reverse=FALSE`, the lexicon is applied on the first layer of the document
#'  mixture (as in a JST model). When `reverse=TRUE`, the lexicon is applied to
#'  the second layer of the document mixture (as in a reverse-JST model).
#'
#' @seealso Fitting a model: \code{\link[=fit.sentopicsmodel]{fit()}},
#'   extracting top words: [top_words()]
#' @family topic models
#'
#' @keywords internal
#'
#' @return `r roxygen_sentopicsmodel_return("sentopicsmodel")`
#'
#' @note The model is an S3 list containing the model parameters and, after
#'   fitting, the estimated mixtures.
#'
#'   - `tokens` is the tokens object stored after preprocessing
#'   - `vocabulary` contains the set of words of the corpus
#'   - `it` tracks the number of Gibbs sampling iterations
#'   - `za` is the list of latent assignments, aligned to the `tokens` object
#'     with padding removed
#'   - `logLikelihood` stores the log-likelihood at each iteration when
#'     requested, with a breakdown into hierarchical components as an attribute
#'
#' @export
#' @examples
#' LDA(ECB_press_conferences_tokens)
#' rJST(ECB_press_conferences_tokens, lexicon = LoughranMcDonald)
sentopicsmodel <- function(
  x,
  lexicon = NULL,
  L1 = 5,
  L2 = 3,
  L1prior = 1,
  L2prior = 5,
  beta = 0.01,
  L1cycle = 0,
  L2cycle = 0,
  reverse = TRUE
) {
  count <- index <- word <- NULL # due to NSE notes in R CMD check

  ## Check arguments
  check_model_count(L1, "L1", 1)
  check_model_count(L2, "L2", 1)
  check_model_count(L1cycle, "L1cycle")
  check_model_count(L2cycle, "L2cycle")
  L1_name <- if (reverse) "alpha / L1prior" else "gamma / L1prior"
  L2_name <- if (reverse) "gamma / L2prior" else "alpha / L2prior"
  check_model_prior(L1prior, L1_name)
  check_model_prior(L2prior, L2_name)
  check_model_prior(beta, "beta")
  if (length(beta) != 1L) {
    stop("`beta` must be a single prior value.", call. = FALSE)
  }
  if (L1 < 1 || L2 < 1) {
    stop(
      "The number of topic and sentiments should be equal or greater than 1."
    )
  }
  if ((L1 * L2) == 1L) {
    stop(
      "Impossible to run a model without having multiple topics or sentiments."
    )
  }

  x <- quanteda::as.tokens(x)

  ## Since quanteda 4.5.0, subsetting a tokens object no longer compacts its
  ## type table: types inherited from the parent object are retained even when
  ## they no longer appear. The vocabulary is built from the type table, so
  ## these phantom types would inflate it (and break the type/feature alignment
  ## in computeFcm()). Drop the unused types before building the model.
  x <- recompileTypes(x)

  if (reverse) {
    S <- L2
  } else {
    S <- L1
  }
  if (reverse) {
    Sdim <- "L2"
  } else {
    Sdim <- "L1"
  }

  vocabulary <- makeVocabulary(x, lexicon, S)
  x <- vocabulary$toks
  vocabulary <- vocabulary$vocabulary

  clean <- cleanPadding(x)
  check_retained_tokens(clean)

  if (length(L1prior) == 1L) {
    L1prior <- matrix(L1prior, L1, 1)
  }
  if (length(L2prior) == 1L) {
    L2prior <- matrix(L2prior, L1 * L2, 1)
  }
  if (length(L2prior) == L2) {
    L2prior <- matrix(rep(L2prior, times = L1), L1 * L2, 1)
  }

  if (length(L1prior) != L1) {
    stop("Incorrect prior dimension for `", L1_name, "`.", call. = FALSE)
  }
  if (length(L2prior) != L1 * L2) {
    stop("Incorrect prior dimension for `", L2_name, "`.", call. = FALSE)
  }

  ## set as matrix incoming vectors
  dim(L1prior) <- c(L1, 1)
  dim(L2prior) <- c(L1 * L2, 1)

  model <- list(
    vocabulary = vocabulary,
    tokens = x,
    za = lapply(lengths(clean), integer),
    L1 = L1,
    L2 = L2,
    L1cycle = L1cycle,
    L2cycle = L2cycle
  )

  cpp_model <- methods::new(cpp_sentopicsmodel, reverse)

  cpp_model$init(
    clean,
    model$za,
    nrow(vocabulary),
    L1,
    L2,
    as.integer(vocabulary$lexicon) - 1,
    L1prior,
    beta,
    L2prior,
    L1cycle,
    L2cycle
  )

  # extract alpha beta and gamma arrays only once
  model$L1prior <- cpp_model$L1prior
  model$beta <- cpp_model$beta
  check_word_priors(model$beta)
  model$L2prior <- cpp_model$L2prior

  ### TODO: verify that most transfers from C to R and inversely are triggered by pointer

  tmp <- extract_cppModel(cpp_model, core(model))
  model[names(tmp)] <- tmp

  class(model) <- c("sentopicsmodel")
  attr(model, "reverse") <- reverse
  attr(model, "Sdim") <- Sdim
  # if (length(dictVal) > 0) attr(model$vocabulary, "compounds") <- compounds
  reorder_sentopicsmodel(model)
}

# Shared roxygen documentation for the model constructors.
roxygen_sentopicsmodel_return <- function(model) {
  paste(
    sprintf("An S3 object of class `%s`. Models initialized from tokens", model),
    "are not yet fitted. Use [`fit()`][fit.sentopicsmodel] to start or continue Gibbs",
    "sampling and [refit()] to restart with new assignments.",
    "",
    "* [`summary()`][summary.sentopicsmodel] reports the model dimensions,",
    "  prior ranges, iteration count and, after fitting, the leading words.",
    "* [`tokens()`][tokens.sentopicsmodel] extracts the tokens stored in the",
    "  model. [`docvars()`][quanteda::docvars] extracts their document variables.",
    "* [token_assignments()] returns the current assignments for each token.",
    "* [`coef()`][coef.sentopicsmodel] extracts the fitted probability",
    "  distributions. [`melt()`][melt.sentopicsmodel] returns the estimated",
    "  document mixtures in long format.",
    "* [top_words()] ranks words by topic and, where applicable, sentiment.",
    "  [`plot()`][plot.sentopicsmodel] displays the fitted model as a sunburst chart.",
    "* [`logLik()`][logLik.sentopicsmodel] returns the collapsed joint",
    "  log-likelihood of the fitted model.",
    sep = "\n"
  )
}
