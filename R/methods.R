# print -------------------------------------------------------------------

sentopics_print_extend <- function(extended = FALSE, approximate = FALSE) {
  methods <- c("fit", "summary", "coef", "logLik", "melt", "top_words", "plot")
  explain <- c(
    "Estimate the model using Gibbs sampling",
    "Summarize the model, corpus and leading words",
    "Extract fitted probability distributions",
    "Extract the collapsed joint log-likelihood",
    "Extract estimated document-topic/sentiment mixtures",
    "Return a data.table with the top words of each topic/sentiment",
    "Plot a sunburst chart representing the estimated mixtures"
  )
  keep <- !approximate | !methods %in% c("fit", "logLik")
  cat("------------------Useful methods------------------\n")
  cat(sprintf("%-10s:%s", methods[keep], explain[keep]), sep = "\n")
  if (!extended) {
    cat(
      "This message is displayed once per session, unless calling `print(x, extended = TRUE)`\n"
    )
  }
}

sentopics_fit_status <- function(iterations, approximate = FALSE) {
  if (approximate) {
    paste("Imported after", iterations, "iterations.\n")
  } else if (iterations == 0) {
    "Not yet fitted.\n"
  } else {
    paste("Currently fitted by", iterations, "Gibbs sampling iterations.\n")
  }
}

#' Print method for sentopics models
#'
#' @description Print methods for **sentopics** models. Once per session (or
#'   forced by using `extended = TRUE`), it lists the most important function
#'   related to **sentopics** models.
#'
#' @rdname print.sentopicsmodel
#'
#' @param x the model to be printed
#' @param extended if `TRUE`, extends the print to include some helpful related
#'   functions. Automatically displayed once per session.
#' @param ... not used
#'
#' @return No return value, called for side effects (printing).
#'
#' @export
print.sentopicsmodel <- function(x, extended = FALSE, ...) {
  approximate <- isTRUE(attr(x, "approx"))
  if (identical(attr(x, "reverse"), FALSE)) {
    topics <- x$L2
    sentiments <- x$L1
  } else {
    topics <- x$L1
    sentiments <- x$L2
  }
  cat(
    "A sentopicsmodel topic model with",
    topics,
    "topics and",
    sentiments,
    "sentiments.",
    sentopics_fit_status(x$it, approximate)
  )
  if (getOption("sentopics_print_extended", TRUE) | extended) {
    sentopics_print_extend(extended, approximate)
    options(sentopics_print_extended = FALSE)
  }
  ##TODO: add models paremeters? ex: # cat("Model parameters: alpha = ")
}

#' @rdname print.sentopicsmodel
#' @export
print.rJST <- function(x, extended = FALSE, ...) {
  cat(
    "A reverse-JST model with",
    x$K,
    "topics and",
    x$S,
    "sentiments.",
    sentopics_fit_status(x$it)
  )
  if (getOption("sentopics_print_extended", TRUE) | extended) {
    sentopics_print_extend(extended)
    options(sentopics_print_extended = FALSE)
  }
}

#' @rdname print.sentopicsmodel
#' @export
print.LDA <- function(x, extended = FALSE, ...) {
  approximate <- isTRUE(attr(x, "approx"))
  cat(
    "An LDA model with",
    x$K,
    "topics.",
    sentopics_fit_status(x$it, approximate)
  )
  if (getOption("sentopics_print_extended", TRUE) | extended) {
    sentopics_print_extend(extended, approximate)
    options(sentopics_print_extended = FALSE)
  }
}

#' @rdname print.sentopicsmodel
#' @export
print.JST <- function(x, extended = FALSE, ...) {
  cat(
    "A JST model with",
    x$S,
    "sentiments and",
    x$K,
    "topics.",
    sentopics_fit_status(x$it)
  )
  if (getOption("sentopics_print_extended", TRUE) | extended) {
    sentopics_print_extend(extended)
    options(sentopics_print_extended = FALSE)
  }
}

#' @export
print.multi_chains <- function(x, ...) {
  x <- lapply(x, identity)
  NextMethod()
}

#' @export
print.top_words <- function(x, ...) {
  if (!is.null(attr(x, "method"))) {
    colnames(x)[colnames(x) == "value"] <-
      paste0("value[", attr(x, "method"), "]")
  }
  NextMethod()
}

# summary -----------------------------------------------------------------

#' Summarize a topic model
#'
#' @param object A model created by [LDA()], [JST()], [rJST()] or [sentopicsmodel()].
#' @param x A summary returned by `summary(object)`.
#' @param ... Unused.
#' @return `summary()` returns a `summary.sentopicsmodel` list containing the
#'   model and corpus dimensions, fitting status, iteration count and prior
#'   ranges. For fitted models, the summary includes the collapsed joint
#'   log-likelihood and a `top_words` component containing the result of
#'   `top_words(object, 5, method = "probability")`. `print()` groups the
#'   words by the model dimensions and returns its input invisibly.
#' @note For models imported without latent topic assignments for each token,
#'   `summary()` omits prior ranges and reports `NA` for the collapsed joint
#'   log-likelihood.
#' @seealso [coef.sentopicsmodel()], [logLik.sentopicsmodel()], [top_words()].
#' @export
#' @examples
#' model <- LDA(ECB_press_conferences_tokens[1:10], K = 2)
#' summary(model)
#' summary(fit(model, 5, displayProgress = FALSE))
summary.sentopicsmodel <- function(object, ...) {
  out <- model_overview(object)
  out$fitted <- object$it > 0
  out$iterations <- object$it
  out$approximate <- isTRUE(attr(object, "approx"))
  if (!out$approximate) {
    priors <- switch(out$model,
      sentopicsmodel = c("L1prior", "L2prior", "beta"),
      LDA = c("alpha", "beta"),
      c("alpha", "beta", "gamma")
    )
    out$priors <- lapply(object[priors], range)
  }
  out$logLik <- as.numeric(stats::logLik(object))
  if (out$fitted) {
    out$top_words <- top_words(object, 5, method = "probability")
  }
  class(out) <- "summary.sentopicsmodel"
  out
}

model_overview <- function(x, model = class(x)[1L], base = x) {
  reverse <- attr(x, "reverse")
  out <- list(
    model = model,
    documents = length(base$tokens),
    tokens = sum(quanteda::ntoken(base$tokens, remove_padding = TRUE)),
    vocabulary = nrow(base$vocabulary)
  )
  if (model == "sentopicsmodel") {
    return(c(out, list(L1 = x$L1, L2 = x$L2, reverse = reverse)))
  }
  if (!is.null(x$K)) {
    return(c(out, list(K = x$K, S = x$S)))
  }
  # Inside multi_chains, all models are stored by layer.
  topics <- if (reverse) x$L1 else x$L2
  sentiments <- if (model != "LDA") {
    if (reverse) x$L2 else x$L1
  }
  c(out, list(K = topics, S = sentiments))
}

print_model_overview <- function(x) {
  cat("Model: ", x$model, sep = "")
  if (x$model == "sentopicsmodel") {
    cat("  L1: ", x$L1, "  L2: ", x$L2, "  Reverse: ", x$reverse, sep = "")
  } else {
    cat("  Topics: ", x$K, sep = "")
    if (!is.null(x$S)) cat("  Sentiments: ", x$S, sep = "")
  }
  cat("\n")
  cat(
    "Documents: ", x$documents, "  Tokens: ", x$tokens,
    "  Vocabulary size: ", x$vocabulary, "\n", sep = ""
  )
}

#' @rdname summary.sentopicsmodel
#' @export
print.summary.sentopicsmodel <- function(x, ...) {
  if (x$approximate) {
    cat(
      "! This model was imported into sentopics without latent variable assignments.\n",
      "  Some statistics may be unavailable or approximate.\n\n",
      sep = ""
    )
  }
  print_model_overview(x)
  if (!is.null(x$priors)) {
    ranges <- vapply(x$priors, function(bounds) {
      paste(format(unique(bounds), trim = TRUE), collapse = " to ")
    }, character(1))
    cat("Priors: ", paste(names(ranges), ranges, sep = " = ", collapse = ", "), "\n",
        sep = "")
  }
  if (!x$fitted) {
    cat("Status: Unfitted\n")
    return(invisible(x))
  }
  cat("Iterations: ", x$iterations, "\n", sep = "")
  cat("Collapsed joint log-likelihood: ", format(x$logLik), "\n", sep = "")
  cat("\nLeading words by probability:\n")
  word <- NULL
  groups <- intersect(names(x$top_words), c("topic", "sentiment", "L1", "L2"))
  top <- x$top_words[
    , list(n_words = .N, words = paste(word, collapse = ", ")), by = groups
  ]
  # Keep the words beside their labels even on a narrow console.
  n <- min(nrow(top), getOption("max.print") %/% ncol(top))
  columns <- lapply(names(top), function(name) {
    values <- as.character(top[[name]][seq_len(n)])
    format(c(name, values), justify = if (name == "words") "none" else "right")
  })
  writeLines(do.call(paste, columns))
  if (n < nrow(top)) cat("Rows omitted: ", nrow(top) - n, "\n", sep = "")
  invisible(x)
}

#' Summarize multiple topic model chains
#'
#' @param object A `multi_chains` object from [`fit()`][fit.sentopicsmodel]
#'   or [refit()].
#' @param x A summary returned by `summary(object)`.
#' @param ... Unused.
#' @return `summary()` returns a `summary.multi_chains` list containing shared
#'   model and corpus dimensions, the chain count and a `chains` data frame
#'   with iterations and collapsed joint log-likelihoods for individual chains.
#'   `print()` returns its input invisibly.
#' @seealso [logLik.sentopicsmodel()], [chains_scores()].
#' @export
#' @examples
#' chains <- fit(LDA(ECB_press_conferences_tokens[1:10], K = 2), 5,
#'               nChains = 2, displayProgress = FALSE)
#' summary(chains)
summary.multi_chains <- function(object, ...) {
  base <- attr(object, "base")
  chains <- unclass(object)
  if (!length(chains)) stop("No chains to summarize.", call. = FALSE)
  if (any(vapply(chains, is.null, logical(1)))) {
    stop("Missing chain. Check the selected chain names or indices.", call. = FALSE)
  }
  labels <- names(chains)
  if (is.null(labels)) labels <- paste0("chain", seq_along(chains))
  out <- model_overview(chains[[1L]], attr(object, "containedClass"), base)
  out$nChains <- length(chains)
  out$chains <- data.frame(
    chain = labels,
    iterations = vapply(chains, function(x) x$it, numeric(1)),
    logLik = vapply(chains, function(x) {
      core(x) <- base
      as.numeric(stats::logLik(x))
    }, numeric(1)),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
  class(out) <- "summary.multi_chains"
  out
}

#' @rdname summary.multi_chains
#' @export
print.summary.multi_chains <- function(x, ...) {
  print_model_overview(x)
  cat("Chains: ", x$nChains, "\n", sep = "")
  print(x$chains, row.names = FALSE)
  invisible(x)
}

# plot --------------------------------------------------------------------

#' Plot a topic model using Plotly
#'
#' @description Summarize and plot a **sentopics** model using a sunburst chart
#'   from the [plotly::plotly] library.
#'
#' @param x a model created from the [LDA()], [JST()] or [rJST()] function and
#'   estimated with [`fit()`][fit.sentopicsmodel]
#' @param nWords the number of words per topic/sentiment to display in the outer
#'   layer of the plot
#' @param layers specifies the number of layers for the sunburst chart. This
#'   will restrict the output to the `layers` uppermost levels of the chart. For
#'   example, setting `layers = 1` will only display the top level of the
#'   hierarchy (topics for an LDA model).
#' @param sort if `TRUE`, sorts the plotted topics in a decreasing frequency.
#' @param ... not used
#'
#' @return A `plotly` sunburst chart.
#'
#' @export
#' @seealso [top_words()] [LDAvis()]
#' @examples
#' lda <- LDA(ECB_press_conferences_tokens)
#' lda <- fit(lda, 100)
#' plot(lda, nWords = 5)
#'
#' # only displays the topic proportions
#' plot(lda, layers = 1)
## TODO: add other methods than probability?
plot.sentopicsmodel <- function(x, nWords = 15, layers = 3, sort = FALSE, ...) {
  if (x$it < 1) {
    stop("Estimate the model with fit() before plotting.", call. = FALSE)
  }
  mis <- missingSuggets(c("plotly", "RColorBrewer"))
  if (length(mis) > 0) {
    stop(
      "Suggested packages are missing for the plot.sentopicsmodel function.\n",
      "Please install first the following packages: ",
      paste0(mis, collapse = ", "),
      ".\n",
      "Install command: install.packages(",
      deparse(mis),
      ")"
    )
  }

  class <- class(x)[1]
  x <- as.sentopicsmodel(x)
  real <- prob <- L1 <- L2 <- id <- value <- parent <- color <- NULL # due to NSE notes in R CMD check
  l1 <- l2 <- l3 <- NULL ## in case they exist in environment
  mixtureStats <- melt(x)
  L1_name <- colnames(mixtureStats)[2]
  L2_name <- colnames(mixtureStats)[1]
  # if (topicsOnly) method <- "topics" else method <- "probability"

  if (layers > 0) {
    l1 <- mixtureStats[,
      list(value = sum(prob) / length(x$tokens)),
      by = L1_name
    ]
    # l1$name <- l1[[L1_name]]
    l1$name <- create_labels(x, class, flat = FALSE)[["L1"]]
    l1$parent <- ""
    l1$id <- paste0("l1_", as.numeric(l1[[L1_name]]))
    if (x$L1 < 10) {
      if (x$L1 < 3) {
        l1$color <- RColorBrewer::brewer.pal(3, "Set1")[seq(nrow(l1))]
      } else {
        l1$color <- RColorBrewer::brewer.pal(nrow(l1), "Set1")
      }
    } else {
      l1$color <- grDevices::colorRampPalette(
        RColorBrewer::brewer.pal(7, "Set1")
      )(x$L1)
    }

    l1$real <- l1$value
  }
  if (layers > 1) {
    l2 <- mixtureStats[,
      list(value = sum(prob) / length(x$tokens)),
      by = c(L1_name, L2_name)
    ]
    l2$name <- l2[[L2_name]]
    l2$parent <- paste0("l1_", as.numeric(l2[[L1_name]]))
    l2$id <- paste0(l2$parent, paste0("l2_", as.numeric(l2[[L2_name]])))
    l2$real <- l2$value
    ## Not working. Neet update
    # if (topicsOnly) l2 <- l2[, list(value = sum(value)), by = list(L1)][, id := paste0("l1_", L1, "l2_1")]
    for (i in l1[[L1_name]]) {
      cols <- spreadColor(l1[l1[[L1_name]] == i, color], x$L2)
      l2[l2[[L1_name]] == i, color := cols]
      l2[l2[[L1_name]] == i, real := (real / l1[l1[[L1_name]] == i, real])]
    }
  }
  if (layers > 2 | (layers > 1 & class == "LDA")) {
    l3 <- top_words_dt(x, nWords, "probability")
    l3$name <- l3$word
    l3$parent <- paste0("l1_", l3$L1, "l2_", l3$L2)
    l3$id <- paste0(l3$parent, l3$name)
    l3$real <- l3$value
    ## need to rescale l3 to sum up to l2. multiplying by 0.9 for a small space between groups
    ## It's okay as real is used to show the accurate probabilities
    for (i in unique(l3$parent)) {
      sub_l2 <- l2[id == i, value]
      sub_l3 <- l3[parent == i, value]

      l3[parent == i, "value"] <- (sub_l2 / sum(sub_l3) * 0.9) * sub_l3
      l3[parent == i, "color" := l2[id == i, "color"]]
    }
  }

  LIST <- list(l1[, -1], l2[, -(1:2)], l3[, -(1:3)])
  data <- data.table::rbindlist(LIST, use.names = TRUE)

  if (class == "LDA") {
    data <- data[!grepl("^l1_[0-9]+$", parent)]
    data$parent <- sub("l2_[0-9]+$", "", data$parent)
  }

  # reorder data clockwise
  if (sort) {
    data <- data[order(value)]
  } else {
    data <- data[.N:1, ]
  }

  fig <- plotly::plot_ly(
    ids = data$id,
    labels = data$name,
    parents = data$parent,
    values = data$value,
    type = "sunburst",
    rotation = 180,
    branchvalues = "total",
    leaf = list(opacity = 1),
    marker = list(colors = data$color),
    sort = FALSE,
    hovertemplate = "%{label}\n%{customdata:.2%}<extra></extra>",
    customdata = data$real,
    hoverlabel = list(font = list(size = 20))
  )

  fig
}


#' Plot the distances between topic models (chains)
#'
#' @description Plot the results of `chains_distances(x)` using multidimensional
#'   scaling. See [chains_distances()] for details on the distance computation
#'   and [stats::cmdscale()] for the implementation of the multidimensional
#'   scaling.
#'
#' @inheritParams chains_distances
#'
#' @param x a `multi_chains` object containing at least three chains, obtained
#'   with [`fit()`][fit.sentopicsmodel] and `nChains >= 3`.
#' @param ... not used
#' @seealso [chains_distances()] [cmdscale()]
#'
#' @return Invisibly, the coordinates of each topic model resulting from the
#'   multidimensional scaling.
#'
#' @examples
#' models <- LDA(ECB_press_conferences_tokens)
#' models <- fit(models, 10, nChains = 5)
#' plot(models)
#' @export
plot.multi_chains <- function(
  x,
  ...,
  method = c(
    "euclidean",
    "hellinger",
    "cosine",
    "minMax",
    "naiveEuclidean",
    "invariantEuclidean"
  )
) {
  check_fitted_chains(x)
  if (attr(x, "nChains") < 3) {
    stop("At least 3 chains are required for proper plotting.")
  }
  method <- match.arg(method)
  d <- stats::as.dist(chains_distances(x, method))
  coord <- stats::cmdscale(d)
  ## Possible ggplot2 way of doing it
  # local({
  #   coord <- data.table::as.data.table(coord)
  #   coord$maxLik <- sapply(x, function(xx) max(xx$logLikelihood))
  #   coord$lastLik <- sapply(x, function(xx) tail(xx$logLikelihood, 1))
  #   coord
  #   print(ggplot(coord, aes(x = V1, y = V2, colour = lastLik)) + geom_point(size = 4))
  # })
  plot(
    coord[, 1],
    coord[, 2],
    type = "n",
    xlab = "Coordinate 1",
    ylab = "Coordinate 2",
    main = paste0("Chains multidimensional scaling of ", deparse(substitute(x)))
  )
  graphics::text(coord[, 1], coord[, 2], rownames(coord), cex = 0.8)
  graphics::abline(h = 0, v = 0, col = "gray75")
  invisible(coord)
}

#' @rdname top_words
#' @param ... Unused.
#' @export
plot.top_words <- function(x, ...) {
  word <- value <- overall <- label <- NULL
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install ggplot2 to plot top words.", call. = FALSE)
  }
  if (!nrow(x)) stop("No top words to plot.", call. = FALSE)

  method <- attr(x, "method")
  groups <- intersect(names(x), c("topic", "sentiment", "L1", "L2"))
  top <- as.data.frame(x)
  top$outer <- x[[groups[1L]]]
  if (length(groups) == 1L) {
    top$label <- top$outer
  } else {
    top$label <- interaction(top$outer, x[[groups[2L]]], sep = "_", lex.order = TRUE)
  }
  ggplot2::ggplot(
    top,
    ggplot2::aes(reorder_within(word, value, label), value, fill = outer)
  ) +
    {
      if (method == "frequency") {
        ggplot2::geom_col(
          ggplot2::aes(y = overall),
          show.legend = FALSE,
          fill = "grey",
          alpha = .8
        )
      }
    } +
    ggplot2::geom_col(show.legend = FALSE) +
    ggplot2::facet_wrap(
      . ~ label,
      strip.position = "top",
      scales = "free"
    ) +
    ggplot2::coord_flip() +
    scale_x_reordered() +
    ggplot2::labs(x = "word", y = method) +
    ggplot2::theme(
      strip.text.x = ggplot2::element_text(
        margin = ggplot2::margin(.5, 0, 3, 0)
      )
    )
}

# fit --------------------------------------------------------------------

# Only sentiment is mutable by reference. Keep its columns in a small R object
# owned by the chain; unlike an environment, object.size() includes its contents.
new_chain_sentiment_cache <- function(tokens) {
  cache <- list()
  vars <- attr(tokens, "docvars")
  attr(cache, "columns") <- vars[sentiment_columns(vars)]
  attr(cache, "derived") <- isTRUE(attr(tokens, "sentiment_not_external"))
  attr(cache, "method") <- attr(tokens, "sentiment_method")
  cache
}

restore_chain_core <- function(x, base, copy = FALSE) {
  tokens <- x$tokens
  cache <- attr(x, "sentiment_cache")
  if (is.null(cache) && !is.null(tokens)) {
    cache <- attr(tokens, "sentiment_cache")
  }
  core(x) <- if (copy) data.table::copy(base) else base
  # Older objects stored tokens on every chain. Retain their metadata when
  # restoring them, but newly fitted chains store only the sentiment cache.
  if (!is.null(tokens)) {
    x$tokens <- if (copy) data.table::copy(tokens) else tokens
  }
  if (is.null(cache)) {
    cache <- new_chain_sentiment_cache(x$tokens)
    if (!copy && !is.null(tokens)) {
      data.table::setattr(tokens, "sentiment_cache", cache)
      cache <- attr(tokens, "sentiment_cache")
    }
  } else if (copy) {
    cache <- data.table::copy(cache)
  }
  vars <- attr(x$tokens, "docvars")
  vars[sentiment_columns(vars)] <- NULL
  columns <- attr(cache, "columns")
  for (name in names(columns)) {
    vars[[name]] <- columns[[name]]
  }
  # Ordinary attribute assignment makes a temporary token header. Its token
  # vectors and non-sentiment docvar columns still reference the shared core.
  attr(x$tokens, "docvars") <- vars
  attr(x$tokens, "sentiment_not_external") <- if (
    isTRUE(attr(cache, "derived"))
  ) {
    TRUE
  }
  attr(x$tokens, "sentiment_method") <- attr(cache, "method")
  attr(x$tokens, "sentiment_cache") <- if (!copy) cache
  attr(x, "sentiment_cache") <- NULL
  x
}

#' @importFrom generics fit
#' @export
#' @noRd
generics::fit

#' @importFrom generics refit
#' @export
#' @noRd
generics::refit

#' @name fit.sentopicsmodel
#' @aliases fit grow
#' @title Estimate a topic model
#'
#' @description This function is used to estimate a topic model created by
#'   [LDA()], [JST()] or [rJST()]. In essence, this function iterates a Gibbs
#'   sampler MCMC.
#'
#' @param object a model created with [LDA()], [JST()] or [rJST()], or a
#'   `multi_chains` object to continue fitting.
#' @param iterations a finite nonnegative integer giving the number of additional
#'   Gibbs iterations. Zero rebuilds the current output without drawing samples.
#' @param nChains number of chains to fit. Only additional chains of an unfitted
#'   model start with new assignments. For a `multi_chains` object, this
#'   argument is ignored and all existing chains are continued.
#' @param displayProgress if `TRUE`, a progress bar will be displayed indicating
#'   the progress of the computation. When `nChains` is greater than 1, this
#'   requires the package \pkg{progressr} and optionally \pkg{progress}.
#' @param computeLikelihood if set to `FALSE`, does not compute the likelihood
#'   at each iteration. This can slightly decrease the computing time.
#' @param seed for reproducibility, a seed can be provided.
#' @param ... arguments passed to other methods. Not used.
#'
#' @return an object of the same class as `object`, or a `multi_chains` object
#'   if `nChains` is greater than 1.
#'
#' @section Parallelism: When `nChains > 1`, the function can take advantage of
#'   [future.apply::future_lapply] (if installed) to spread the computation over
#'   multiple processes. This requires the specification of a parallel strategy
#'   using [future::plan()]. See the examples below.
#'
#' @seealso [LDA()], [JST()], [rJST()], [refit()]
#'
#' @section Chain metadata:
#'   Tokens, non-sentiment document variables, vocabulary and fixed priors are
#'   stored once in the shared core. Each chain stores only its own raw and
#'   scaled sentiment columns. Accessing a chain assembles a temporary token
#'   view with those columns; computing sentiment does not change another
#'   chain's values. `as.list(chains)` makes independent copies; `copy = FALSE`
#'   retains references to the shared core and each chain's sentiment cache.
#' @export
#' @examples
#' model <- rJST(ECB_press_conferences_tokens)
#' fit(model, 10)
#'
#' # -- Parallel computation --
#' require(future.apply)
#' future::plan("multisession", workers = 2) # Set up 2 workers
#' fit(model, 10, nChains = 2)
#'
#' future::plan("sequential") # Shut down workers
NULL

#' @rdname fit.sentopicsmodel
#' @export
#' @usage NULL
fit.LDA <- function(
  object,
  iterations = 100,
  nChains = 1,
  displayProgress = TRUE,
  computeLikelihood = TRUE,
  seed = NULL,
  ...
) {
  if (isTRUE(attr(object, "approx"))) {
    stop("Not possible for approximated models")
  }
  as.LDA(fit(
    as.sentopicsmodel(object),
    iterations = iterations,
    nChains = nChains,
    displayProgress = displayProgress,
    computeLikelihood = computeLikelihood,
    seed = seed
  ))
}

#' @rdname fit.sentopicsmodel
#' @export
#' @usage NULL
fit.rJST <- function(
  object,
  iterations = 100,
  nChains = 1,
  displayProgress = TRUE,
  computeLikelihood = TRUE,
  seed = NULL,
  ...
) {
  as.rJST(fit(
    as.sentopicsmodel(object),
    iterations = iterations,
    nChains = nChains,
    displayProgress = displayProgress,
    computeLikelihood = computeLikelihood,
    seed = seed
  ))
}

#' @rdname fit.sentopicsmodel
#' @export
#' @usage NULL
fit.JST <- function(
  object,
  iterations = 100,
  nChains = 1,
  displayProgress = TRUE,
  computeLikelihood = TRUE,
  seed = NULL,
  ...
) {
  as.JST(fit(
    as.sentopicsmodel(object),
    iterations = iterations,
    nChains = nChains,
    displayProgress = displayProgress,
    computeLikelihood = computeLikelihood,
    seed = seed
  ))
}

#' @rdname fit.sentopicsmodel
#' @export
fit.sentopicsmodel <- function(
  object,
  iterations = 100,
  nChains = 1,
  displayProgress = TRUE,
  computeLikelihood = TRUE,
  seed = NULL,
  ...
) {
  check_model_count(iterations, "iterations")
  check_model_count(nChains, "nChains", 1)
  start_time <- Sys.time()

  ## force deep copy
  object <- data.table::copy(object)
  if (isTRUE(iterations > 0)) {
    object <- invalidate_model_sentiment(object)
  }

  if (nChains == 1) {
    attr(object$tokens, "sentiment_cache") <- NULL
    if (!is.null(seed)) {
      set.seed(seed * (object$it + 1))
    }
    ## rebuild c++ model
    base <- core(object) ## need to protect base$cleaned from gc
    cpp_model <- rebuild_cppModel(object, base)
    cpp_model$iterate(iterations, displayProgress, computeLikelihood)
    tmp <- extract_cppModel(cpp_model, base)
    object[names(tmp)] <- tmp
    reorder_sentopicsmodel(object)
  } else if (nChains > 1) {
    ## CMD check
    chains <- NULL

    base <- core(object)
    attr(base$tokens, "sentiment_cache") <- NULL
    core(object) <- NULL

    if (!is.null(seed)) {
      seed <- seed * (object$it + 1)
    }

    FUN <- function(i) {
      report_time <- Sys.time()
      report_processed <- 0L

      ## need to duplicate memory location of x$za. Otherwise, all chains
      ## share the same memory location
      object$za <- data.table::copy(object$za)
      new_chain_sentiment_cache <- get(
        "new_chain_sentiment_cache",
        envir = getNamespace("sentopics")
      )
      attr(object, "sentiment_cache") <- new_chain_sentiment_cache(base$tokens)
      rebuild_cppModel <- get(
        "rebuild_cppModel",
        envir = getNamespace("sentopics")
      )
      cpp_model <- rebuild_cppModel(object, base)
      ## generate different initial assignment for each chain
      if (object$it == 0 & i > 1) {
        cpp_model$initAssignments()
      }
      if (iterations > 0) {
        for (chunk in c(
          rep(chunkProgress, iterations %/% chunkProgress),
          iterations %% chunkProgress
        )) {
          cpp_model$iterate(chunk, FALSE, computeLikelihood)

          report_processed <- report_processed + chunk
          if ((Sys.time() - report_time) > 1) {
            # not too often
            difftime <- difftime(Sys.time(), start_time)
            p(
              amount = report_processed,
              message = sprintf("Elapsed: %.2f %s", difftime, units(difftime))
            )
            report_time <- Sys.time()
            report_processed <- 0L
          }
        }
      }

      if (report_processed > 0L) {
        # if remaining update
        difftime <- difftime(Sys.time(), start_time)
        p(
          amount = report_processed,
          message = sprintf("Elapsed: %.2f %s", difftime, units(difftime))
        )
      }

      extract_cppModel <- get(
        "extract_cppModel",
        envir = getNamespace("sentopics")
      )
      tmp <- extract_cppModel(cpp_model, base)
      object[names(tmp)] <- tmp
      object
    }

    expr <- quote({
      if (requireNamespace("future.apply", quietly = TRUE)) {
        if (is.null(seed)) {
          seed <- TRUE
        }
        environment(FUN) <- globalenv()
        chains <- future.apply::future_lapply(
          1:nChains,
          FUN,
          future.seed = seed,
          future.globals = list(
            object = object,
            base = base,
            iterations = iterations,
            chunkProgress = chunkProgress,
            computeLikelihood = computeLikelihood,
            p = p,
            start_time = start_time
          )
        )
      } else {
        if (requireNamespace("future", quietly = TRUE)) {
          if (!inherits(future::plan(), "sequential")) {
            message(
              "It seems that a parallel setup is registered, but `future.apply` is not installed. Did you omit installing it? Proceeding sequential computation..."
            )
          }
        }
        ## TODO: align RNGs?
        if (!is.null(seed)) {
          set.seed(seed)
        }
        chains <- lapply(1:nChains, FUN)
      }

      names(chains) <- paste0("chain", 1:nChains)
      class(chains) <- "multi_chains"
      attr(chains, "nChains") <- nChains
      attr(chains, "base") <- base
      attr(chains, "containedClass") <- "sentopicsmodel"
    })

    if (displayProgress & !requireNamespace("progressr", quietly = TRUE)) {
      message(
        "The `progressr` package is required to track progress of multiple chains."
      )
      displayProgress <- FALSE
    }

    if (displayProgress) {
      ## determine how often the progress bar is refreshed (too high refresh rate can negatively affect performance)
      # chunkProgress <- min(max((iterations * nChains) %/% 10, 10), 1000, iterations)
      chunkProgress <- min(100, iterations)
      progressr::with_progress(
        {
          p <- progressr::progressor(
            steps = nChains * iterations + 0.001,
            enable = displayProgress
          )
          eval(expr)
          difftime <- difftime(Sys.time(), start_time)
          p(
            message = sprintf(
              "Done! Elapsed: %.2f %s",
              difftime,
              units(difftime)
            ),
            amount = 0.001
          )
        },
        handlers = custom_handler()
      )
    } else {
      chunkProgress <- iterations
      p <- function(...) {}
      environment(p) <- globalenv()
      eval(expr)
    }

    chains
  } else {
    stop("Incorrect number of chains specified.")
  }
}

#' Reinitialize and re-estimate a topic model
#'
#' @description This function is used to re-estimate a topic model from new
#'   assignments of the latent variables. It retains the data and current
#'   priors, discards the previous likelihood trace and resets the iteration
#'   count to zero. The original model is unchanged.
#'
#' @aliases refit
#' @inheritParams fit.sentopicsmodel
#' @inherit fit.sentopicsmodel return
#' @param object a model created with the [LDA()], [JST()], [rJST()] or
#'   [sentopicsmodel()] function.
#' @param iterations a finite nonnegative integer giving the number of Gibbs
#'   iterations. Zero returns a reinitialized, unfitted model.
#' @param nChains if set above 1, the model will be fitted multiple times
#'   from various starting positions. Latent variables will be re-initialized
#'   for each chain, even if `object` has been fitted before.
#' @param seed for reproducibility, a seed can be provided. It controls both
#'   the initial assignments and subsequent Gibbs sampling.
#' @seealso [`fit()`][fit.sentopicsmodel] to continue estimation from the
#'   current assignments.
#' @examples
#' model <- LDA(ECB_press_conferences_tokens[1:20], K = 3)
#' model <- fit(model, iterations = 10)
#' refit(model, iterations = 10, seed = 42)
#' refit(model, iterations = 0, seed = 42)
#' @export
refit.sentopicsmodel <- function(
  object,
  iterations = 100,
  nChains = 1,
  displayProgress = TRUE,
  computeLikelihood = TRUE,
  seed = NULL,
  ...
) {
  if (isTRUE(attr(object, "approx"))) {
    stop("Not possible for approximated models")
  }
  # Seed once so initialization and sampling use the same random stream.
  if (!is.null(seed)) {
    set.seed(seed)
  }
  object <- reset(object)
  fit(
    object,
    iterations = iterations,
    nChains = nChains,
    displayProgress = iterations > 0 && displayProgress,
    computeLikelihood = computeLikelihood,
    ...
  )
}

#' @rdname fit.sentopicsmodel
#' @export
fit.multi_chains <- function(
  object,
  iterations = 100,
  nChains = NULL,
  displayProgress = TRUE,
  computeLikelihood = TRUE,
  seed = NULL,
  ...
) {
  check_model_count(iterations, "iterations")
  start_time <- Sys.time()
  object <- data.table::copy(object)

  ## CMD check
  chains <- NULL

  nChains <- attr(object, "nChains")
  base <- attr(object, "base")
  if (isTRUE(iterations > 0)) {
    base <- invalidate_model_sentiment(base)
  }
  containedClass <- attr(object, "containedClass")

  object <- unclass(object) ## unclass to prevent usage of `[[.multi_chains`
  object <- lapply(object, as.sentopicsmodel) ## return to sentopicsmodel objects
  if (isTRUE(iterations > 0)) {
    object <- lapply(object, invalidate_model_sentiment)
  }

  ## erase posterior in each chain to limit memory transfers
  for (i in seq_along(object)) {
    object[[i]][["L1post"]] <- object[[i]][["L2post"]] <- object[[i]][[
      "phi"
    ]] <- NULL
  }

  if (!is.null(seed)) {
    seed <- seed * (object[[1]]$it + 1)
  }

  FUN <- function(object) {
    report_time <- Sys.time()
    report_processed <- 0L
    new_chain_sentiment_cache <- get(
      "new_chain_sentiment_cache",
      envir = getNamespace("sentopics")
    )
    if (is.null(attr(object, "sentiment_cache"))) {
      attr(object, "sentiment_cache") <- new_chain_sentiment_cache(
        if (is.null(object$tokens)) base$tokens else object$tokens
      )
    }
    object$tokens <- NULL

    rebuild_cppModel <- get(
      "rebuild_cppModel",
      envir = getNamespace("sentopics")
    )
    cpp_model <- rebuild_cppModel(object, base)

    chunks <- if (iterations == 0) {
      0
    } else {
      c(
        rep(chunkProgress, iterations %/% chunkProgress),
        iterations %% chunkProgress
      )
    }
    for (chunk in chunks) {
      cpp_model$iterate(chunk, FALSE, computeLikelihood)

      report_processed <- report_processed + chunk
      if ((Sys.time() - report_time) > 1) {
        # not too often
        difftime <- difftime(Sys.time(), start_time)
        p(
          amount = report_processed,
          message = sprintf("Elapsed: %.2f %s", difftime, units(difftime))
        )
        report_time <- Sys.time()
        report_processed <- 0L
      }
    }
    if (report_processed > 0L) {
      # if remaining update
      difftime <- difftime(Sys.time(), start_time)
      p(
        amount = report_processed,
        message = sprintf("Elapsed: %.2f %s", difftime, units(difftime))
      )
    }

    extract_cppModel <- get(
      "extract_cppModel",
      envir = getNamespace("sentopics")
    )
    tmp <- extract_cppModel(cpp_model, base)
    object[names(tmp)] <- tmp
    object
  }

  expr <- quote({
    if (requireNamespace("future.apply", quietly = TRUE)) {
      if (is.null(seed)) {
        seed <- TRUE
      }
      environment(FUN) <- globalenv()
      chains <- future.apply::future_lapply(
        object,
        FUN,
        future.seed = seed,
        future.globals = list(
          object = object,
          base = base,
          iterations = iterations,
          chunkProgress = chunkProgress,
          computeLikelihood = computeLikelihood,
          p = p,
          start_time = start_time
        )
      )
    } else {
      if (requireNamespace("future", quietly = TRUE)) {
        if (!inherits(future::plan(), "sequential")) {
          message(
            "It seems that a parallel setup is registered, but `future.apply` is not installed. Did you omit installing it? Proceeding sequential computation..."
          )
        }
      }
      ## TODO: align RNGs?
      if (!is.null(seed)) {
        set.seed(seed)
      }
      chains <- lapply(object, FUN)
    }

    class(chains) <- "multi_chains"
    attr(chains, "nChains") <- nChains
    attr(chains, "base") <- base
    attr(chains, "containedClass") <- containedClass
  })

  if (displayProgress & !requireNamespace("progressr", quietly = TRUE)) {
    message(
      "The `progressr` package is required to track progress of multiple chains."
    )
    displayProgress <- FALSE
  }

  if (displayProgress) {
    ## determine how often the progress bar is refreshed (too high refresh rate can negatively affect performance)
    # chunkProgress <- min(max((iterations * nChains) %/% 10, 10), 1000, iterations)
    chunkProgress <- min(100, iterations)
    progressr::with_progress(
      {
        p <- progressr::progressor(
          steps = nChains * iterations + 0.001,
          enable = displayProgress
        )
        eval(expr)
        difftime <- difftime(Sys.time(), start_time)
        p(
          message = sprintf(
            "Done! Elapsed: %.2f %s",
            difftime,
            units(difftime)
          ),
          amount = 0.001
        )
      },
      handlers = custom_handler()
    )
  } else {
    chunkProgress <- iterations
    p <- function(...) {}
    environment(p) <- globalenv()
    eval(expr)
  }

  chains
}

# Retain `grow` methods for compatibility

#' @rdname fit.sentopicsmodel
#' @export
#' @usage NULL
grow <- function(
  object,
  iterations = 100,
  nChains = 1,
  displayProgress = TRUE,
  computeLikelihood = TRUE,
  seed = NULL,
  ...
) {
  UseMethod("grow")
}
#' @rdname fit.sentopicsmodel
#' @export
#' @usage NULL
grow.LDA <- fit.LDA
#' @rdname fit.sentopicsmodel
#' @export
#' @usage NULL
grow.rJST <- fit.rJST
#' @rdname fit.sentopicsmodel
#' @export
#' @usage NULL
grow.JST <- fit.JST
#' @rdname fit.sentopicsmodel
#' @export
#' @usage NULL
grow.sentopicsmodel <- fit.sentopicsmodel
#' @rdname fit.sentopicsmodel
#' @export
#' @usage NULL
grow.multi_chains <- fit.multi_chains

reset <- function(object) {
  ## Preserve the caller's assignments and cached metadata.
  object <- data.table::copy(object)
  object <- invalidate_model_sentiment(object)

  class <- class(object)[1]
  object <- as.sentopicsmodel(object)
  object$it <- 0
  object$logLikelihood <- empty_likelihood_trace(0)
  object$phi <- object$L2post <- object$L1post <- NULL

  base <- core(object) ## need to protect base$cleaned from gc
  cpp_model <- rebuild_cppModel(object, base)
  cpp_model$initAssignments()
  # object <- utils::modifyList(object, extract_cppModel(cpp_model, core(object)))
  tmp <- extract_cppModel(cpp_model, base)
  object[names(tmp)] <- tmp

  fun <- get(paste0("as.", class))
  fun(reorder_sentopicsmodel(object))
}

#' @noRd
#' @exportS3Method NULL
reset.sentopicsmodel <- function(x, ...) {
  .Deprecated("refit", msg = paste(
    "reset() is deprecated for sentopics models.",
    "Use refit(model, iterations = 0) instead."
  ))
  refit(x, iterations = 0)
}

# logLik ------------------------------------------------------------------

#' Extract the collapsed joint log-likelihood
#'
#' @param object A model created by [LDA()], [JST()] or [rJST()].
#' @param ... Unused.
#' @details The score integrates out the document and word distributions,
#'   retaining the observed words and current topic assignments, plus
#'   sentiment assignments for JST and rJST.
#' @note If **topicmodels** is attached, use `stats::logLik(object)` for
#'   LDA models fitted with **sentopics** to avoid a method resolution
#'   conflict.
#' @return An object of class `logLik` with `df = NA` and `nobs` equal to
#'   the number of documents. The value is `NA` for unfitted models and
#'   models imported without token assignments.
#' @importFrom stats logLik
#' @export
#' @examples
#' model <- fit(JST(ECB_press_conferences_tokens[1:10], K = 2), 5,
#'              displayProgress = FALSE)
#' logLik(model)
logLik.sentopicsmodel <- function(object, ...) {
  value <- NA_real_
  if (object$it > 0 && !is.null(object$za) && !isTRUE(attr(object, "approx"))) {
    value <- object$logLikelihood[object$it]
    if (!length(value) || !is.finite(value) || value == 0) {
      value <- multLikelihood(object)["WTS", "logLik"]
    }
  }
  structure(value, df = NA_integer_, nobs = length(object$tokens), class = "logLik")
}

# melt --------------------------------------------------------------------

#' @importFrom data.table melt
#' @export
data.table::melt

#' Melt for sentopicsmodels
#'
#' @author Olivier Delmarcelle
#'
#' @description This function extracts the estimated document mixtures from a
#'   topic model and returns them in a long [data.table::data.table] format.
#'
#' @param data a model created from the [LDA()], [JST()] or [rJST()] function
#'   and estimated with [`fit()`][fit.sentopicsmodel]
#' @param ... not used
#' @param include_docvars if `TRUE`, the melted result will also include the
#'   *docvars* stored in the model's [`tokens`][tokens.sentopicsmodel] object
#'
#' @seealso [top_words()] for extracting representative words,
#'   [data.table::melt()] and [data.table::dcast()]
#'
#' @return A [data.table::data.table] in long format with the estimated
#'   proportion (`prob`) of each topic/sentiment per document (`.id`). For JST
#'   and rJST, the probability is also decomposed into `L1_prob` and `L2_prob`,
#'   representing the probability at each layer of the topic-sentiment
#'   hierarchy.
#'
#' @export
#' @examples
#' # only returns topic proportion for LDA models
#' lda <- LDA(ECB_press_conferences_tokens)
#' lda <- fit(lda, 10)
#' melt(lda)
#'
#' # includes sentiment for JST and rJST models
#' jst <- JST(ECB_press_conferences_tokens)
#' jst <- fit(jst, 10)
#' melt(jst)
melt.sentopicsmodel <- function(data, ..., include_docvars = FALSE) {
  if (data$it <= 0) {
    stop("Nothing to melt. Estimate the model with fit() first.")
  }
  class <- class(data)[1]
  data <- as.sentopicsmodel(data)
  .id <- topic <- sentiment <- prob <- L1_prob <- L2_prob <- NULL # due to NSE notes in R CMD check

  L1stats <- data.table::as.data.table(
    data$L1post,
    sorted = FALSE,
    keep.rownames = ".id"
  )
  L1_name <- names(dimnames(data$L1post))[2]
  L1stats <- melt(
    L1stats,
    id = ".id",
    variable.factor = TRUE,
    variable.name = L1_name,
    value.name = "L1_prob"
  )
  if (attr(data, "Sdim") == "L1") {
    stopifnot(identical(
      levels(L1stats[[L1_name]]),
      levels(data$vocabulary$lexicon)
    ))
  }

  if (class != "LDA") {
    L2stats <- data$L2post
    names(dimnames(L2stats))[3] <- ".id"
    L2_name <- names(dimnames(L2stats))[1]

    L2stats <- data.table::as.data.table(
      L2stats,
      sorted = FALSE,
      value.name = "L2_prob"
    )
    for (i in 1:2) {
      L2stats[[i]] <- factor(L2stats[[i]], levels = dimnames(data$L2post)[[i]])
    }
    if (attr(data, "Sdim") == "L1") {
      stopifnot(identical(
        levels(L2stats[[L1_name]]),
        levels(L1stats[[L1_name]])
      ))
    }
    if (attr(data, "Sdim") == "L2") {
      stopifnot(identical(
        levels(L2stats[[L2_name]]),
        levels(data$vocabulary$lexicon)
      ))
    }

    mixtureStats <- L2stats[L1stats, on = c(".id", L1_name)]
    mixtureStats[, prob := L2_prob * L1_prob]
    mixtureStats$`sentopic` <- interaction(
      mixtureStats[[L1_name]],
      mixtureStats[[L2_name]],
      sep = "_",
      lex.order = TRUE
    )
    data.table::setcolorder(
      mixtureStats,
      c(colnames(mixtureStats)[1:2], "sentopic")
    )

    ## quick integrity check
    if (
      !all(
        isTRUE(all.equal(sum(L2stats$L2_prob), data$L1 * length(data$tokens))),
        isTRUE(all.equal(sum(L1stats$L1_prob), length(data$tokens))),
        isTRUE(all.equal(sum(mixtureStats$prob), length(data$tokens)))
      )
    ) {
      stop(
        "Issue found in the computation. Please verify that the input object is correct."
      )
    }
  } else {
    mixtureStats <- L1stats
    data.table::setnames(mixtureStats, "L1_prob", "prob")
    mixtureStats <- mixtureStats[, list(topic, .id, prob)]
  }

  if (include_docvars) {
    columns <- names(mixtureStats)
    vars <- docvars_with_id(data$tokens, reserved = columns)
    if (ncol(vars) > 1L) {
      mixtureStats <- merge(mixtureStats, vars, by = ".id", sort = FALSE)
      data.table::setcolorder(mixtureStats, columns)
    }
  }
  mixtureStats[]
}

# Accessors ---------------------------------------------------------------

#' Extract token assignments from a topic model
#'
#' @param x An [LDA()], [JST()], [rJST()] or [sentopicsmodel()] object.
#'
#' @return A [data.table::data.table] with one row per retained token, in
#'   document and token order. Padding is omitted.
#'
#'   * `.id` is the document name and `.position` is the one-based index of
#'     `word` within that document in `tokens(x)`. Padding leaves gaps in
#'     the positions.
#'   * `topic` gives the assigned topic. JST and rJST also include `sentiment`
#'     for the assigned sentiment and `lexicon` for the category matched during
#'     preprocessing (`NA` for unmatched words).
#'   * For [sentopicsmodel()] objects, the assignments are labelled `L1` and
#'     `L2` in layer order, followed by `lexicon`.
#'
#' @details The assignments are those of the current Gibbs sampler state.
#'   Before fitting, these are the initial assignments. This function cannot
#'   be used with models imported without token assignments, such as models
#'   fitted with **stm** or with `method = "VEM"` in **topicmodels**.
#'
#' @seealso [`tokens()`][tokens.sentopicsmodel], [top_words()], [sentopics_labels()]
#' @export
#' @examples
#' model <- rJST(ECB_press_conferences_tokens[1:10], K = 2,
#'               lexicon = LoughranMcDonald)
#' model <- fit(model, 5, seed = 42, displayProgress = FALSE)
#' assignments <- token_assignments(model)
#' head(assignments)
#' assignments[sentiment != "neutral", mean(!is.na(lexicon))]
token_assignments <- function(x) {
  if (!inherits(x, "sentopicsmodel")) {
    stop("Supply a single sentopics model.", call. = FALSE)
  }
  if (is.null(x$za)) {
    stop("Token assignments are unavailable for this model.", call. = FALSE)
  }

  model <- class(x)[1L]
  x <- as.sentopicsmodel(x)
  labels <- create_labels(x, model, flat = FALSE)
  toks <- unclass(x$tokens)
  ids <- unlist(toks, use.names = FALSE)
  keep <- ids > 0L
  positions <- sequence(lengths(toks))[keep]
  ids <- ids[keep]
  docs <- rep(names(toks), lengths(x$za))
  words <- x$vocabulary$word[ids]

  # The second layer varies fastest within each first-layer category.
  z <- unlist(x$za, use.names = FALSE) - 1L
  first <- factor(z %/% x$L2 + 1L, levels = seq_len(x$L1), labels = labels$L1)
  if (model == "LDA") {
    return(data.table(.id = docs, .position = positions, word = words, topic = first))
  }
  second <- factor(z %% x$L2 + 1L, levels = seq_len(x$L2), labels = labels$L2)
  out <- data.table(.id = docs, .position = positions, word = words,
                    L1 = first, L2 = second, lexicon = x$vocabulary$lexicon[ids])
  if (model == "JST") {
    setnames(out, c("L1", "L2"), c("sentiment", "topic"))
    setcolorder(out, c(".id", ".position", "word", "topic", "sentiment", "lexicon"))
  } else if (model == "rJST") {
    setnames(out, c("L1", "L2"), c("topic", "sentiment"))
  }
  out
}

fitted_distributions <- function(object, components) {
  if (object$it < 1) {
    stop("Estimate the model with fit() before extracting coefficients.", call. = FALSE)
  }
  object[components]
}

#' Extract fitted probability distributions
#'
#' @param object A fitted [LDA()], [JST()], [rJST()] or [sentopicsmodel()] object.
#' @param ... Unused.
#'
#' @return A named list of fitted probability matrices and arrays with the
#'   same dimension order and labels as in the fitted model.
#'
#'   * `theta` gives topic probabilities by document (document x topic) in
#'     LDA and rJST. In JST these are conditional on sentiment
#'     (topic x sentiment x document).
#'   * `phi` gives word probabilities in LDA (word x topic), JST
#'     (word x topic x sentiment) and rJST (word x sentiment x topic).
#'   * `pi` gives sentiment probabilities in JST (document x sentiment) and
#'     rJST (sentiment x topic x document). LDA has no `pi`.
#'
#'   For a low-level [sentopicsmodel()] object, `coef()` returns `L1post`,
#'   `L2post` and `phi` in their original layer order.
#'
#' @seealso [melt.sentopicsmodel()] for long-format document mixtures.
#' @importFrom stats coef
#' @export
#' @examples
#' model <- fit(LDA(ECB_press_conferences_tokens[1:10], K = 2), 5,
#'              displayProgress = FALSE)
#' cf <- coef(model)
#' names(cf)
#' cf$theta[1:2, ]
coef.sentopicsmodel <- function(object, ...) {
  fitted_distributions(object, c("L1post", "L2post", "phi"))
}

#' @rdname coef.sentopicsmodel
#' @export
coef.LDA <- function(object, ...) {
  fitted_distributions(object, c("theta", "phi"))
}

#' @rdname coef.sentopicsmodel
#' @export
coef.JST <- function(object, ...) {
  fitted_distributions(object, c("theta", "phi", "pi"))
}

#' @rdname coef.sentopicsmodel
#' @export
coef.rJST <- function(object, ...) {
  fitted_distributions(object, c("theta", "phi", "pi"))
}

## TODO: structure() for attributes ie structure(NextMethod(), class="foo")?
#' @export
`[[.multi_chains` <- function(x, i, ...) {
  base <- attr(x, "base")
  containedClass <- attr(x, "containedClass")

  x <- NextMethod()
  x <- restore_chain_core(x, base)

  fun <- get(paste0("as.", containedClass))
  fun(reorder_sentopicsmodel(x))
}

##TODO: add test for this?
#' @export
`$.multi_chains` <- function(x, name, ...) {
  if (!name %in% names(x)) {
    #### This wont work with "alpha" "gamma" because they are under sentopicsmodel form
    x <- attr(x, "base")
    x <- NextMethod()
  } else {
    base <- attr(x, "base")
    containedClass <- attr(x, "containedClass")
    x <- NextMethod()
    x <- restore_chain_core(x, base)
    fun <- get(paste0("as.", containedClass))
    x <- fun(reorder_sentopicsmodel(x))
  }

  x
}

#' @export
`[.multi_chains` <- function(x, i, ...) {
  if (missing(i) && ...length() == 0L) return(x)
  base <- attr(x, "base")
  rng <- attr(x, "rng")[i]
  containedClass <- attr(x, "containedClass")
  x <- NextMethod()

  attr(x, "base") <- base
  attr(x, "nChains") <- length(x)
  attr(x, "rng") <- rng
  attr(x, "containedClass") <- containedClass
  # TODO : check attributes?

  class(x) <- "multi_chains"

  x
}

#' @export
`as.list.multi_chains` <- function(x, copy = TRUE, ...) {
  x <- unclass(x)
  for (i in seq_along(x)) {
    x[[i]] <- restore_chain_core(x[[i]], attr(x, "base"), copy = copy)
  }

  fun <- get(paste0("as.", attr(x, "containedClass")))
  x[] <- lapply(x, function(xi) fun(reorder_sentopicsmodel(xi)))
  attr(x, "base") <- NULL
  x

  # res <- list()
  # for (i in seq_along(x)) {
  #   res[[i]] <- data.table::copy(x[[i]])
  # }
  # names(res) <- names(x)
  # res
}


# quanteda ----------------------------------------------------------------

#' @importFrom quanteda docvars
#' @export
quanteda::docvars

#' @method docvars sentopicsmodel
#' @export
docvars.sentopicsmodel <- function(x, field = NULL) {
  quanteda::docvars(x$tokens, field = field)
}

docvars_with_id <- function(tokens, first = NULL, reserved = ".id") {
  vars <- quanteda::docvars(tokens)
  # Keep model column names intact and disambiguate only the returned docvars.
  names(vars) <- make.unique(c(reserved, names(vars)))[-seq_along(reserved)]
  res <- data.table(.id = names(tokens), vars)
  data.table::setcolorder(res, intersect(c(".id", first), names(res)))
  res
}

#' @importFrom quanteda tokens
#' @export
quanteda::tokens

#' Extract tokens from a sentopics model
#'
#' Extract the tokens stored in the model, including any transformations
#' performed during initialization or import.
#'
#' @param x An [LDA()], [JST()], [rJST()] or [sentopicsmodel()] object.
#' @param ... Additional arguments passed to [quanteda::tokens()] to process
#'   the stored tokens.
#'
#' @return A [quanteda::tokens] object. By default, the token order and
#'   document variables are preserved.
#' @export
#' @examples
#' jst <- JST(ECB_press_conferences_tokens[1:10], lexicon = LoughranMcDonald)
#' tokens(jst)
#' lda <- LDA(tokens(jst))
tokens.sentopicsmodel <- function(x, ...) {
  if (...length() == 0L) {
    return(x$tokens)
  }
  quanteda::tokens(x$tokens, ...)
}
