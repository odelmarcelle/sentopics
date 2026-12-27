#' Extract and plot the most representative words from topics
#'
#' @author Olivier Delmarcelle
#'
#' @description `top_words()` ranks words within each topic or each combination
#'   of topic and sentiment. Use `plot()` to display the scores in the resulting
#'   table or `plot_top_words()` to plot directly from a fitted model.
#'
#' @param x For `top_words()` and `plot_top_words()`, a fitted model created by
#'   [LDA()], [JST()], [rJST()] or [sentopicsmodel()]. For `plot()`, a
#'   `top_words` object returned by `top_words()`.
#' @param nWords the number of top words to extract
#' @param method specify if a re-ranking function should be applied before
#'   returning the top words. See Details for a description of each method.
#' @param output determines the output of the function
#' @param subset allows to subset using a logical expression, as in [subset()].
#'   Particularly useful to limit the number of observation on plot outputs. The
#'   logical expression uses topic and sentiment *indices* rather than their
#'   label. It is possible to subset on both topic and sentiment but adding a
#'   `&` operator between two expressions.
#' @param w only used when `method = "FREX"`. Determines the weight assigned to
#'   the exclusivity score at the expense of the frequency score.
#'
#' @return By default, `top_words()` returns a `data.table` of class `top_words`
#'   containing the selected words and their scores. With `output = "matrix"`,
#'   it returns a matrix of words. With `output = "plot"`, it returns a
#'   `ggplot2` plot, as do `plot_top_words()` and `plot()`.
#'
#' @details `"frequency"` ranks top words according to their frequency
#'   within a topic. This method also reports the overall frequency of
#'   each word. When returning a plot, the overall frequency is
#'   represented with a grey bar.
#'
#'   `"probability"` uses the estimated topic-word mixture \eqn{\phi} to
#'   rank top words.
#'
#'   `"term-score"` implements the re-ranking method from Blei and
#'   Lafferty (2009). This method down-weights terms that have high
#'   probability in all topics using the following score:
#'   \deqn{\text{term-score}_{k,v} = \phi_{k, v}\log\left(\frac{\phi_{k,
#'   v}}{\left(\prod^K_{j=1}\phi_{j,v}\right)^{\frac{1}{K}}}\right),} for
#'   topic \eqn{k}, vocabulary word \eqn{v} and number of topics \eqn{K}.
#'
#'   `"FREX"` implements the re-ranking method from Bischof and Airoldi
#'   (2012). The weight \eqn{w} balances topic exclusivity and topic-word
#'   probability. For word \eqn{v} in topic \eqn{k}, the score is
#'   \deqn{\text{FREX}_{k,v}=\left(\frac{w}{\text{ECDF}\left(
#'   \frac{\phi_{k,v}}{\sum_{j=1}^K\phi_{j,v}}\right)}
#'   + \frac{1-w}{\text{ECDF}\left(\phi_{k,v}\right)} \right)^{-1},}
#'   where \eqn{\text{ECDF}} is the empirical cumulative distribution
#'   function. In this formula, \eqn{K} counts topics for LDA and
#'   topic-sentiment combinations for JST and rJST.
#'
#'
#' @references Blei, DM. and Lafferty, JD. (2009). [Topic
#'   models.](https://www.taylorfrancis.com/chapters/edit/10.1201/9781420059458-12/topic-models-david-blei-john-la%EF%AC%80erty). In *Text Mining*,
#'   chapter 4, 101--124.
#'
#'   Bischof JM. and Airoldi, EM. (2012). [Summarizing Topical Content
#'   with Word Frequency and
#'   Exclusivity.](https://dl.acm.org/doi/10.5555/3042573.3042578). In
#'   *Proceedings of the 29th International Conference on International
#'   Conference on Machine Learning*, ICML'12, 9--16.
#'
#'
#' @import data.table
#' @export
#' @seealso [melt.sentopicsmodel()] for extracting estimated mixtures
#' @examples
#' model <- LDA(ECB_press_conferences_tokens)
#' model <- fit(model, 10)
#' words <- top_words(model)
#' words
#' top_words(model, output = "matrix")
#' top_words(model, method = "FREX")
top_words <- function(
  x,
  nWords = 10,
  method = c("frequency", "probability", "term-score", "FREX"),
  output = c("data.frame", "plot", "matrix"),
  subset,
  w = .5
) {
  if (x$it < 1) {
    stop("No top words yet. Iterate the model with fit() first.")
  }
  class <- class(x)[1]
  method <- match.arg(method)
  output <- match.arg(output)
  x <- reorder_sentopicsmodel(x)
  top <- top_words_dt(x, nWords, method, w)
  if (!missing(subset)) {
    if (attr(x, "reverse")) {
      env <- list(topic = quote(L1), sentiment = quote(L2))
    } else {
      env <- list(sentiment = quote(L1), topic = quote(L2))
    }
    subset <- do.call(
      substitute,
      list(
        substitute(subset),
        env
      )
    )
    top <- subset(top, eval(subset))
  }

  switch(
    output,
    "matrix" = {
      res <- matrix(top$word, nrow = nWords)
      tmp <- top$L2 + (x$L2) * (top$L1 - 1)
      colnames(res) <- create_labels(x, class)[unique(tmp)]
      res
    },
    "plot" = ,
    "data.frame" = {
      labs <- create_labels(x, class, flat = FALSE)
      for (i in names(labs)) {
        top[[i]] <- factor(
          top[[i]],
          levels = seq_along(labs[[i]]),
          labels = labs[[i]]
        )
      }
      if (class %in% c("rJST", "LDA")) {
        colnames(top) <-
          sub(
            "L1",
            "topic",
            sub("L2", "sentiment", colnames(top), fixed = TRUE),
            fixed = TRUE
          )
      }
      if (class == "JST") {
        colnames(top) <-
          sub(
            "L1",
            "sentiment",
            sub("L2", "topic", colnames(top), fixed = TRUE),
            fixed = TRUE
          )
      }
      if (class == "LDA") {
        top$sentiment <- NULL
      }
      if (output == "plot") plot(top) else top
    }
  )
}

top_words_dt <- function(
  x,
  nWords = 10,
  method = c("frequency", "probability", "term-score", "FREX"),
  w = .5
) {
  ## CMD check
  word <- value <- prob <- tprob <- sprob <- exclusivity <- NULL
  phiStats <- x$phi
  # Removing dimnames in order to have topic and sentiment number only in the next table
  dimnames(phiStats)[2:3] <- list(NULL, NULL)
  phiStats <- data.table::as.data.table(phiStats, sort = FALSE)
  colnames(phiStats) <- c("word", "L2", "L1", "value")

  # Add epsilon to avoid division per zero
  epsilon <- 10^-100

  method <- match.arg(method)

  switch(
    method,
    "frequency" = {
      freq <- rebuild_zw(x, array = TRUE)
      freq <- aperm(freq, c(3, 1, 2))
      overall <- rowSums(freq)
      freq <- data.table::as.data.table(freq, sort = FALSE)
      colnames(freq) <- c("word", "L2", "L1", "value")
      freq$overall <- rep(overall, times = x$L1 * x$L2)
      freq$word <- phiStats$word
      phiStats <- freq
    },
    "term-score" = {
      phiStats <-
        phiStats[
          #apply smoothing on value to avoid 0 probability from lexicon words
          ,
          list(word, L1, L2, value = value + .Machine$double.eps)
        ][,
          list(
            L1,
            L2,
            value = value * (log(value) - mean(log(value)))
          ),
          by = word
        ]
    },
    "FREX" = {
      if (w < 0 | w > 1) {
        stop("The argument 'w' should be constrained between 0 and 1.")
      }

      phiStats[, "exclusivity" := value / sum(value), by = word]
      phiStats <-
        phiStats[,
          list(
            word,
            value = (w /
              (data.table::frank(exclusivity, ties.method = "max") / .N) +
              (1 - w) / (data.table::frank(value, ties.method = "max") / .N))^-1
          ),
          by = c("L1", "L2")
        ]
    },
    "topics" = {
      ## TODO: to update?
      #### disregard sentiments and compute probability mass for each L1
      tmp <- melt(x)[,
        list(prob = mean(prob), tprob = mean(tprob)),
        by = list(L1, L2)
      ]
      tmp[, sprob := prob / tprob]
      phiStats <- phiStats[tmp, on = c("L1", "L2")][, value := value * sprob]
      phiStats <- phiStats[, list(value = sum(value)), by = list(word, L1)]
      phiStats[, L2 := 1L]
    }
  )
  top_words <- phiStats[
    order(-value, word),
    utils::head(.SD, nWords),
    by = list(L1, L2)
  ][order(L1, L2)]
  class(top_words) <- c("top_words", class(phiStats))
  attr(top_words, "method") <- method
  top_words
}

#' @rdname top_words
#' @export
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' plot(words)
#' plot_top_words(model)
#' plot_top_words(model, subset = topic %in% 1:2)
#'
#' jst <- JST(ECB_press_conferences_tokens)
#' jst <- fit(jst, 10)
#' plot_top_words(jst)
#' plot_top_words(jst, subset = topic %in% 1:2 & sentiment == 3)
plot_top_words <- function(
  x,
  nWords = 10,
  method = c("frequency", "probability", "term-score", "FREX"),
  subset,
  w = .5
) {
  eval(substitute(
    top_words(x, nWords, method, output = "plot", e, w),
    list(e = substitute(subset))
  ))
}


#' Coherence of estimated topics
#'
#' @author Olivier Delmarcelle
#'
#' @description Computes various coherence based metrics for topic models. It
#'   assesses the quality of estimated topics based on co-occurrences of words.
#'   For best results, consider cleaning the initial tokens object with `padding
#'   = TRUE`.
#'
#' @param x a model created from the [LDA()], [JST()] or [rJST()] function and
#'   estimated with \code{\link[=fit.sentopicsmodel]{fit()}}
#' @param method the coherence method used.
#' @param nWords the number of words in each topic used for evaluation.
#' @param window optional. The maximum distance between two tokens to be
#' considered *co-occurring* for the coherence measure. Distance is expressed in
#'   token positions. If `NULL`, use the default window for each coherence
#'   metric (10 for C_NPMI and 110 for C_V). Providing an integer or `"boolean"`
#'   to this argument will override the default. If `"boolean"`, co-occurences
#'   will simply take place if the two words are present in the same document.
#'   This argument has no effect if the `NPMIs` argument is also provided.
#' @param NPMIs optional NPMI matrix. If provided, skip the computation of NPMI
#'   between words, substantially decreasing computing time.
#'
#' @return A vector or matrix containing the coherence score of each topic.
#' @details Currently, only C_NPMI and C_V are documented. The implementation
#'   follows Röder & al. (2015). For C_NPMI, the sliding window is 10 whereas it
#'   is 110 for C_V.
#'
#' @references Röder, M., Both, A., & Hinneburg, A. (2015). [Exploring the Space
#'   of Topic Coherence
#'   Measures](https://dl.acm.org/doi/10.1145/2684822.2685324). In *Proceedings
#'   of the Eighth ACM International Conference on Web Search and Data Mining*,
#'   399-–408.
#' @export
coherence <- function(
  x,
  nWords = 10,
  method = c("C_NPMI", "C_V"),
  window = NULL,
  NPMIs = NULL
) {
  UseMethod("coherence")
}
#' @export
coherence.LDA <- function(
  x,
  nWords = 10,
  method = c("C_NPMI", "C_V"),
  window = NULL,
  NPMIs = NULL
) {
  res <- coherence(as.sentopicsmodel(x), nWords, method, window, NPMIs)
  rowSums(res)
}
#' @export
coherence.JST <- function(
  x,
  nWords = 10,
  method = c("C_NPMI", "C_V"),
  window = NULL,
  NPMIs = NULL
) {
  ### TODO: need to make this more robust
  coherence(as.sentopicsmodel(x), nWords, method, window, NPMIs)
}
#' @export
coherence.rJST <- function(
  x,
  nWords = 10,
  method = c("C_NPMI", "C_V"),
  window = NULL,
  NPMIs = NULL
) {
  coherence(as.sentopicsmodel(x), nWords, method, window, NPMIs)
}

#' @export
coherence.sentopicsmodel <- function(
  x,
  nWords = 10,
  method = c("C_NPMI", "C_V"),
  window = NULL,
  NPMIs = NULL
) {
  method <- match.arg(method)

  if (is.null(window)) {
    window_C_NPMI <- 10
    window_C_V <- 110
  } else {
    window_C_NPMI <- window_C_V <- window
  }

  stopifnot(is.numeric(nWords))
  nWords <- as.integer(nWords)
  if (nWords < 2) {
    stop("The number of words must be at least 2.")
  }
  if (inherits(x, "sentopicsmodel")) {
    switch(
      method,
      C_NPMI = C_NPMI(x, nWords, window_C_NPMI, NPMIs = NPMIs),
      C_V = C_V(x, nWords, window_C_V, NPMIs = NPMIs),
      stop("Undefined method")
    )
  } else {
    stop("Please provide a correct sentopicsmodel object")
  }
}


#' Distances between topic models (chains)
#'
#' @author Olivier Delmarcelle
#'
#' @description Computes the distance between different estimates of a topic
#'   model. Since the estimation of a topic model is random, the results may
#'   largely differ as the process is repeated. This function allows to compute
#'   the distance between distinct realizations of the estimation process.
#'   Estimates are referred to as *chains*.
#'
#' @param x a valid `multi_chains` object, obtained through the estimation of a
#'   topic model using \code{\link[=fit.sentopicsmodel]{fit()}} and the argument
#'   `nChains` greater than `1`.
#' @param method the method used to measure the distance between chains.
#' @param ... further arguments passed to internal distance functions.
#'
#' @details The `method` argument determines how are computed distance.
#'
#'  - `euclidean` finds the pairs of topics that minimizes and returns the total
#'  Euclidean distance.
#'  - `hellinger` does the same but based on the Hellinger distance.
#'  - `cosine` does the same but based on the Cosine distance.
#'  - `minMax` computes the maximum distance among the best pairs of distances.
#'  Inspired by the *minimum-matching distance* from Tang et al. (2014).
#'  - `naiveEuclidean` computes the Euclidean distance without searching for the
#'  best pairs of topics.
#'  - `invariantEuclidean` computes the best pairs of topics for all allowed
#'  permutations of topic indices. For JST and reverse-JST models, the two-
#'  levels hierarchy of document-sentiment-topic leads some permutations of
#'  indices to represent a drastically different outcome. This setting restricts
#'  the set of permutations to the ones that do not change the interpretation of
#'  the model. Equivalent to `euclidean` for LDA models.
#'
#' @return A matrix of distance between the elements of `x`
#' @examples
#' model <- LDA(ECB_press_conferences_tokens)
#' model <- fit(model, 10, nChains = 5)
#' chains_distances(model)
#'
#' @seealso [plot.multi_chains()] [chains_scores()]
#' @references Tang, J., Meng, Z., Nguyen, X., Mei, Q., and Zhang, M. (2014).
#'   [Understanding the Limiting Factors of Topic Modeling via Posterior
#'   Contraction Analysis](https://proceedings.mlr.press/v32/tang14.html). In
#'   *Proceedings of the 31st International Conference on Machine Learning*, 32,
#'   90--198.
#' @export
chains_distances <- function(
  x,
  method = c(
    "euclidean",
    "hellinger",
    "cosine",
    "minMax",
    "naiveEuclidean",
    "invariantEuclidean"
  ),
  ...
) {
  if (!inherits(x, "multi_chains")) {
    stop("Please provide a correct multi_chains object")
  }

  x <- as.sentopicsmodel(x)
  # avoid copying base to each chain
  x <- as.list(x, copy = FALSE)

  method <- match.arg(method)
  switch(
    method,
    "cosine" = cosineDistances(x),
    "hellinger" = hellingerDistances(x),
    "euclidean" = euclideanDistances(x),
    "naiveEuclidean" = naiveEuclideanDistances(x),
    "minMax" = minMaxEuclidean(x),
    "invariantEuclidean" = invariantEuclideanOptim(x, ...),
    stop("Error in distance method")
  )
}

#' Compute scores of topic models (chains)
#'
#' Compute the log-likelihood and mean topic coherence of each chain.
#'
#' @param x a valid `multi_chains` object, obtained through the estimation of a
#'   topic model using \code{\link[=fit.sentopicsmodel]{fit()}} and the argument
#'   `nChains` greater than `1`.
#' @param nWords the number of words used to compute coherence. See
#'   [coherence()].
#' @param window optional. If `NULL`, use the default window for each coherence
#'   metric (10 for C_NPMI and 110 for C_V). It is possible to override these
#'   default windows by providing an integer or `"boolean"` to this argument,
#'   determining a new window size for all measures.
#'
#' @return A [data.table::data.table] with one row per chain in input order.
#'   The character column `chain` contains the chain names or, for unnamed
#'   input, `"chain1"`, `"chain2"` and so on. The four score columns are numeric.
#'
#'   * `logLikelihood` is the log-likelihood at the last iteration.
#'   * `max_logLikelihood` is the highest evaluated log-likelihood, including
#'     the last iteration.
#'   * `C_NPMI` and `C_V` are the mean [coherence()] scores across topics.
#'
#' @section Parallelism:
#'   If **future.apply** is installed, chains are scored using
#'   [future.apply::future_lapply()] with the strategy set by [future::plan()].
#'   Otherwise, chains are scored sequentially.
#'
#' @examples
#' model <- LDA(ECB_press_conferences_tokens[1:10])
#' model <- fit(model, 10, nChains = 5)
#' scores <- chains_scores(model, window = 5)
#' scores
#' scores$chain[which.max(scores$C_V)]
#' chains_scores(model, window = "boolean")
#'
#' # -- Parallel computation --
#' require(future.apply)
#' future::plan("multisession", workers = 2) # Set up 2 workers
#' chains_scores(model, window = "boolean")
#'
#' future::plan("sequential") # Shut down workers
#'
#' @seealso [chains_distances()] [coherence()]
#'
#' @export
chains_scores <- function(x, window = NULL, nWords = 10) {
  if (!inherits(x, "multi_chains")) {
    stop("Please provide a correct multi_chains object")
  }

  if (!length(x)) stop("No chains to score.", call. = FALSE)

  if (is.null(window)) {
    NPMIsW <- computeNPMI(x$tokens, 110)
    NPMIs10 <- computeNPMI(x$tokens, 10)
  } else {
    NPMIsW <- NPMIs10 <- computeNPMI(x$tokens, window)
  }

  # avoid copying base to each chain # could be further optimized
  x <- as.list(x, copy = FALSE)
  if (is.null(names(x))) names(x) <- paste0("chain", seq_along(x))

  FUN <- function(x) {
    multLikelihood <- get("multLikelihood", envir = getNamespace("sentopics"))
    logLikelihood <- c(utils::tail(x$logLikelihood, 1))
    if (is.na(logLikelihood) || logLikelihood == 0) {
      logLikelihood <- multLikelihood(x)[1, 1]
    }
    evaluatedLikelihoods <- x$logLikelihood[!is.na(x$logLikelihood)]

    list(
      logLikelihood = logLikelihood,
      max_logLikelihood = max(c(evaluatedLikelihoods, logLikelihood)),
      C_NPMI = mean(sentopics::coherence(
        x, nWords, method = "C_NPMI", NPMIs = NPMIs10
      )),
      C_V = mean(sentopics::coherence(
        x, nWords, method = "C_V", NPMIs = NPMIsW
      ))
    )
  }
  scores <- if (requireNamespace("future.apply", quietly = TRUE)) {
    environment(FUN) <- globalenv()
    future.apply::future_lapply(
      x,
      FUN,
      future.seed = FALSE,
      future.globals = list(
        nWords = nWords,
        NPMIsW = NPMIsW,
        NPMIs10 = NPMIs10
      )
    )
  } else {
    lapply(x, FUN)
  }

  data.table::rbindlist(scores, idcol = "chain")
}
