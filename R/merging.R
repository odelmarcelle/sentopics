#' Merge topics into fewer themes
#'
#' @description This operation is especially useful for the analysis of the
#'   model's output, by grouping together topics that share a common theme.
#'
#' @param x a [LDA()] or [rJST()] model.
#' @param merging_list a list where each element is an integer vector containing
#'   the indices of topics to be merged. List names, if supplied, become the
#'   labels of the aggregated themes and must be unique. For rJST, these
#'   names cannot end in `_scaled`.
#'
#' @return A [LDA()] or [rJST()] model with the merged topics.
#'
#' @details Topics are aggregated at the word assignment level. New
#'   document-topic and topic-word probabilities are derived from the aggregated
#'   assignments.
#'
#'   For rJST, the sentiment probabilities within a merged theme are also
#'   recomputed from pooled sentiment counts and pooled `gamma` priors.
#'   For each document, theme B and sentiment s, the new probability is
#'   `sum(n[k,s] + gamma[k,s]) / sum(n[k,] + gamma[k,])`, where both sums
#'   include all topics k in B and the denominator also sums over sentiments.
#'   The theme's topic probability instead uses pooled topic counts and
#'   `alpha` priors. These two sets of weights generally differ, so merging
#'   topics can change document sentiment, even without further sampling.
#'   It is an aggregation of assignments, rather than a sum of the original
#'   posterior sentiment contributions. To retain those contributions, use
#'   [sentiment_breakdown()] on the original model and sum the desired topics.
#'
#'   Note that the output of this function does not constitute an estimated
#'   topic model, but merely an aggregation to ease the analysis. It is not
#'   advised to use \code{\link[=fit.sentopicsmodel]{fit()}} on the merged topic
#'   model as it will radically affect the content and proportions of the new
#'   themes.
#'
#' @export
#' @seealso [sentopics_labels()]
#' @examples
#' \donttest{lda <- LDA(ECB_press_conferences_tokens, K = 5)
#' lda <- fit(lda, 100)
#' merging_list <- list(
#'   c(1,5),
#'   2:4
#' )
#' merge_topics(lda, merging_list)
#'
#' # also possible with a named list
#' merging_list2 <- list(
#'   mytheme_1 = c(1,5),
#'   mytheme_2 = 2:4
#' )
#' merged <- merge_topics(lda, merging_list2)
#' sentopics_labels(merged)
#'
#' # implemented for rJST
#' rjst <- rJST(ECB_press_conferences_tokens, lexicon = LoughranMcDonald)
#' rjst <- fit(rjst, 100)
#' merge_topics(rjst, merging_list2)}
merge_topics <- function(x, merging_list) {
  if (!inherits(x, c("LDA", "rJST"))) {
    stop("`merge_topics` is only implemented for LDA and rJST models.")
  }
  if (isTRUE(attr(x, "approx"))) {
    stop("Not possible for approximated models")
  }
  ## TODO: check that merging list is numeric or character
  if (length(merging_list) < 2) {
    stop("The aggregation list should include at least two new topics.")
  }
  check_unique_labels(names(merging_list), "topic")
  if (inherits(x, "rJST")) {
    check_rJST_topic_labels(names(merging_list))
  }
  if (is.null(names(merging_list)) | any(is.na(names(merging_list)))) {
    names(merging_list) <- paste0("theme", 1:length(merging_list))
  }
  topic_indices <- unlist(merging_list, use.names = FALSE)
  invalid_indices <- topic_indices[!(topic_indices %in% seq_len(x$K))]
  flag <- all(
    is.numeric(topic_indices),
    length(topic_indices) == x$K,
    length(unique(topic_indices)) == x$K,
    length(invalid_indices) == 0
    # all(unlist(merging_list) %in% seq_len(nrow(textmodel_lda$phi))),
    # all(unlist(merging_list) %in% seq_len(ncol(textmodel_lda$theta)))
    # all(unlist(merging_list) %in% dimnames(x$phi)),
    # all(unlist(merging_list) %in% colnames(x$theta))
  )
  if (!flag) {
    dups <- unname(topic_indices[duplicated(topic_indices)])
    miss <- setdiff(seq_len(x$K), unique(topic_indices))

    if (length(invalid_indices) > 0) {
      invalid_mess <- paste0(
        "\n    The following indice(s) are out of range: ",
        paste0(unique(invalid_indices), collapse = ", ")
      )
    } else {
      invalid_mess <- ""
    }

    if (length(dups) > 0) {
      dup_mess <- paste0(
        "\n    The following indice(s) are duplicated: ",
        paste0(dups, collapse = ", ")
      )
    } else {
      dup_mess <- ""
    }
    if (length(miss) > 0) {
      miss_mess <- paste0(
        "\n    The following indice(s) are missing: ",
        paste0(miss, collapse = ", ")
      )
    } else {
      miss_mess <- ""
    }
    error_message <- paste0(
      "The aggregation list is not valid. Make sure to include all existing topics and to avoid duplicates.",
      dup_mess,
      miss_mess,
      invalid_mess
    )
    stop(error_message)
  }

  ## not super clean but recompute sentiment for rJST model if it was internal
  if (!is.null(attr(x, "sentiment_not_external"))) {
    sent_flag <- TRUE
  } else {
    sent_flag <- FALSE
  }
  if (sent_flag) {
    sentopics_sentiment(x) <- NULL
  }

  newK <- length(merging_list)

  reAssign <- rep(1:newK, times = lengths(merging_list))[order(topic_indices)]
  if (is.null(x$S)) {
    S <- 1
  } else {
    S <- x$S
  }
  reAssignZa <- as.integer(sapply(reAssign, function(y) (y - 1) * S + 1:S))
  x$za <- lapply(x$za, function(x) reAssignZa[x])

  alpha <- matrix(0, newK, ncol(x$alpha))
  for (i in 1:newK) {
    alpha[i, ] <- colSums(x$alpha[reAssign == i, , drop = FALSE])
  }
  x$alpha <- alpha
  beta <- matrix(0, newK * S, ncol(x$beta))
  for (i in 1:(newK * S)) {
    beta[i, ] <- colSums(x$beta[reAssignZa == i, , drop = FALSE])
  }
  x$beta <- beta
  if (!is.null(x$gamma)) {
    gamma <- matrix(0, newK * S, ncol(x$gamma))
    for (i in 1:(newK * S)) {
      gamma[i, ] <- colSums(x$gamma[reAssignZa == i, , drop = FALSE])
    }
    x$gamma <- gamma
  }

  if (x$it > 0) {
    x$theta <- matrix(1 / newK, length(x$tokens), newK)
  }
  if (x$it > 0) {
    x$phi <- array(1 / nrow(x$vocabulary), dim = c(nrow(x$vocabulary), S, newK))
  }
  if (x$it > 0 & !is.null(x$pi)) {
    x$pi <- array(1 / S, dim = c(S, newK, length(x$tokens)))
  }

  if (newK != x$K) {
    x$logLikelihood <- empty_likelihood_trace(x$it)
  }
  x$K <- as.numeric(newK)

  stopifnot(check_integrity(x))
  attr(x, "labels") <- list(L1 = names(merging_list))
  x <- fit(x, 0, displayProgress = FALSE)

  if (sent_flag) {
    sentopics_sentiment(x)
    attr(x, "sentiment_not_external") <- TRUE
  }

  x
}
