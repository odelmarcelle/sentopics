sentiment_columns <- function(vars) {
  names(vars)[
    names(vars) %in%
      c(".sentiment", ".sentiment_scaled") |
      startsWith(names(vars), ".s_")
  ]
}

# Synchronize the public token view and its owning chain's small cache. The
# cache is a regular list with attributes, so copying a model also copies it.
store_sentiment_docvars <- function(
  x,
  vars,
  derived = isTRUE(attr(x$tokens, "sentiment_not_external")),
  method = if (derived) attr(x$tokens, "sentiment_method")
) {
  data.table::setattr(x$tokens, "docvars", vars)
  data.table::setattr(x$tokens, "sentiment_not_external", if (derived) TRUE)
  data.table::setattr(x$tokens, "sentiment_method", method)
  data.table::setattr(x, "sentiment_not_external", if (derived) TRUE)
  cache <- attr(x$tokens, "sentiment_cache")
  if (!is.null(cache)) {
    data.table::setattr(cache, "columns", vars[sentiment_columns(vars)])
    data.table::setattr(cache, "derived", derived)
    data.table::setattr(cache, "method", method)
  }
  invisible(NULL)
}

has_model_sentiment <- function(x, cache = NULL) {
  isTRUE(attr(x, "sentiment_not_external")) ||
    isTRUE(attr(x$tokens, "sentiment_not_external")) ||
    isTRUE(attr(cache, "derived"))
}

# Remove only model-derived sentiment after a sampler state change. External
# sentiment is deliberately stable across fits and resets. Token provenance is
# also needed when a chain is exposed through a temporary class-conversion view.
invalidate_model_sentiment <- function(x) {
  cache <- attr(x, "sentiment_cache")
  if (is.null(cache)) {
    cache <- attr(x$tokens, "sentiment_cache")
  }
  derived <- has_model_sentiment(x, cache)
  if (derived && !is.null(cache)) {
    data.table::setattr(cache, "columns", list())
    data.table::setattr(cache, "derived", FALSE)
    data.table::setattr(cache, "method", NULL)
  }
  if (derived && is.null(x$tokens)) {
    attr(x, "sentiment_not_external") <- NULL
    return(x)
  }
  if (derived) {
    tokens <- x$tokens
    vars <- attr(tokens, "docvars")
    remove <- c(
      ".sentiment",
      ".sentiment_scaled",
      grep("^\\.s_", names(vars), value = TRUE)
    )
    for (name in intersect(remove, names(vars))) {
      vars[[name]] <- NULL
    }
    attr(tokens, "docvars") <- vars
    attr(tokens, "sentiment_not_external") <- NULL
    attr(tokens, "sentiment_method") <- NULL
    x$tokens <- tokens
    attr(x, "sentiment_not_external") <- NULL
  }
  x
}

#' Internal sentiment
#'
#' @family sentopics helpers
#'
#' @author Olivier Delmarcelle
#'
#' @description Compute, extract or replace the internal sentiment of a
#'   `sentopicsmodel`. The internal sentiment is used to create time series using
#'   the functions [sentiment_series()] or [sentiment_topics()]. If the input
#'   model contains a sentiment layer, sentiment can be computed directly from
#'   the output of the model. Otherwise, sentiment obtained externally should be
#'   added for each document.
#'
#' @param x a `sentopicsmodel` created from the [LDA()], [JST()], [rJST()] or
#'   [sentopicsmodel()] function
#' @param method the method used to compute sentiment, see "Methods" below.
#'   Ignored if an internal sentiment is already stored, unless `override` is
#'   `TRUE`.
#' @param override by default, the function computes sentiment only if no
#'   internal sentiment is already stored within the `sentopicsmodel` object.
#'   This avoid, for example, erasing externally provided sentiment. Set to
#'   `TRUE` to force computation of new sentiment values. Only useful for models
#'   with a sentiment layer.
#' @param quiet if `FALSE`, print a message when internal sentiment is found.
#' @param include_docvars if `TRUE` the function will return all docvars stored
#'   in the internal `tokens` object of the model
#'
#' @return A [data.table::data.table] with `.id` and `.sentiment` per document.
#'
#' @details The computed sentiment varies depending on the model. For [LDA],
#'   sentiment computation is not possible.
#'
#'   For [JST], the sentiment is computed on a per-document basis according to
#'   the document-level sentiment mixtures.
#'
#'   For a [rJST] model, sentiment is computed from the sentiment probabilities
#'   conditional on each topic, resulting in `K` sentiment values per document
#'   in the `.s_` columns. The `.sentiment` column is an average of these values,
#'   weighted once by their respective topic proportions.
#'
#' @section Methods:
#'
#'   The function accepts two methods of computing sentiment:
#'
#'   - **proportional** computes the difference between the estimated positive
#'   and negative proportions for each document (and possibly each topic).
#'   \deqn{positive - negative}
#'
#'   - **proportionalPol** computes the difference between positive and negative
#'   proportions, divided by the sum of positive and negative proportions. As a
#'   result, the computed sentiment lies within the (-1;1) interval.
#'   \deqn{\frac{positive - negative}{positive + negative}}{(positive -
#'   negative) / (positive + negative)}
#'
#'   Both methods will lead to the same result for a JST model containing only
#'   negative and positive sentiments.
#'
#' @note The internal sentiment is stored internally in the *docvars* of the
#'   topic model. This means that sentiment may also be accessed through the
#'   [docvars()] function, although this is discouraged.
#'
#'   When sentiment is computed, the result is cached by modifying the model's
#'   `tokens` docvars. If a `.sentiment` docvar already exists and
#'   `override = FALSE`, the value is returned without recomputing or modifying
#'   the model.
#'
#'   Continuing estimation with positive iterations or calling [refit()] clears
#'   model-derived raw and scaled sentiment, so the next extraction uses the new
#'   sampler state. Externally assigned sentiment is retained. A zero-iteration
#'   fit preserves an existing sentiment cache.
#'
#' @section Side effects:
#'   Computing model-derived sentiment caches `.sentiment` and, for rJST,
#'   `.s_*` document variables on `x` without requiring assignment of the return
#'   value. Calls that reuse the cache do not recompute it. The cache belongs to
#'   that model or chain. [sentiment_series()] may also cache scaled values.
#'
#'   Use `quanteda::docvars(x, ".sentiment") <- value` on input tokens or a dfm,
#'   or `sentopics_sentiment(x) <- value` on an existing model. Missing raw
#'   values are rejected when read as well as by the replacement function.
#'   Use `override = TRUE` to recompute sentiment for a fitted JST or rJST model
#'   with both `positive` and `negative` sentiment categories.
#'
#' @export
#' @examples
#' \donttest{# sentiment from an external source can be added to the model
#' lda <- LDA(ECB_press_conferences_tokens)
#' scores <- compute_PicaultRenault_scores(ECB_press_conferences)
#' sentopics_sentiment(lda) <- scores[names(tokens(lda)), "EC"]
#'
#' # using the helper function extracts the stored sentiment
#' sentopics_sentiment(lda)
#'
#' # sentiment is also available as a document variable
#' docvars(lda, ".sentiment")
#'
#' # sentiment can be removed or modified by the assignment operator
#' sentopics_sentiment(lda) <- NULL
#' sentopics_sentiment(lda) <- scores[names(tokens(lda)), "EC"]
#'
#' # for JST models, sentiment can be computed from the output of the model
#' jst <- JST(ECB_press_conferences_tokens, lexicon = LoughranMcDonald)
#' jst <- fit(jst, 100)
#' sentopics_sentiment(jst) # compute sentiment
#'
#' ## for rJST models one sentiment value is computed by topic
#' rjst <- rJST(ECB_press_conferences_tokens, lexicon = LoughranMcDonald)
#' rjst <- fit(rjst, 100)
#' sentopics_sentiment(rjst)}
sentopics_sentiment <- function(
  x,
  method = c("proportional", "proportionalPol"),
  override = FALSE,
  quiet = FALSE,
  include_docvars = FALSE
) {
  ## CMD check
  .id <- positive <- negative <- topic <- L1_prob <- NULL

  docvars <- attr(x$tokens, "docvars")
  has_polarity <- all(c("positive", "negative") %in% levels(x$vocabulary$lexicon))

  if (!override & ".sentiment" %in% names(docvars)) {
    can_compute <- !inherits(x, "LDA") && x$it > 0 && has_polarity
    raw_cols <- c(
      ".sentiment",
      names(docvars)[
        startsWith(names(docvars), ".s_") & !grepl("_scaled$", names(docvars))
      ]
    )
    missing <- raw_cols[vapply(
      raw_cols,
      function(name) anyNA(docvars[[name]]),
      logical(1)
    )]
    if (length(missing)) {
      stop(
        "Stored sentiment contains missing values in ",
        paste(missing, collapse = ", "),
        ". Supply complete values with `sentopics_sentiment(x) <- value`.",
        if (can_compute) " To recompute model sentiment, set `override = TRUE`.",
        call. = FALSE
      )
    }
    if (!quiet && can_compute) {
      message(
        "'.sentiment' docvars found. Returning these values. To re-compute sentiment, please set `override = TRUE`."
      )
    }
    if (include_docvars) {
      res <- docvars_with_id(x$tokens, c(".sentiment", ".sentiment_scaled"))
    } else {
      if (".sentiment_scaled" %in% names(docvars)) {
        res <-
          data.table(
            .id = names(x$tokens),
            .sentiment = docvars$`.sentiment`,
            .sentiment_scaled = docvars$`.sentiment_scaled`
          )
      } else {
        res <- data.table(
          .id = names(x$tokens),
          .sentiment = docvars$`.sentiment`
        )
      }
      if (attr(x, "Sdim") == "L2") {
        idx <- grepl("^\\.s_", names(docvars))
        res <- cbind(res, docvars[, idx])
      }
    }
    return(res[])
  }

  if (inherits(x, "LDA")) {
    stop(
      "Impossible to compute sentiment for an LDA model. Please input first a '.sentiment' docvars by either\n\t1: ensuring the presence of a '.sentiment' docvars in the dfm or tokens object used to create the model.\n\t2: using `sentopics_sentiment(x) <- value` to register a vector of sentiment values in the topic model object."
    )
  }
  if (!has_polarity) {
    stop(
      "Sentiment computation requires defined positive and negative sentiment. Ensure that a lexicon containing negative and positive categories was provided when creating the model or input a '.sentiment' docvars by either\n\t1: ensuring the presence of a '.sentiment' docvars in the dfm or tokens object used to create the model.\n\t2: using `sentopics_sentiment(x) <- value` to register a vector of sentiment values in the topic model object."
    )
  }

  method <- match.arg(method)
  model <- x
  if (class(x)[1] == "sentopicsmodel") {
    model <- if (attr(x, "reverse")) as.rJST(x) else as.JST(x)
  }
  melted <- melt(model, include_docvars = FALSE)
  ## store order to reverse dcast ordering
  # ord <- order(unique(melted$.id))

  switch(
    method,
    proportionalPol = {
      fn <- function(dt) {
        dt[, list(
          .id,
          .sentiment = (positive - negative) / (positive + negative)
        )]
      }
    },
    proportional = {
      fn <- function(dt) {
        dt[, list(.id, .sentiment = (positive - negative))]
      }
    }
  )

  # Remove topic-specific sentiment and scaled values if any
  if (".sentiment_scaled" %in% names(docvars)) {
    docvars$`.sentiment_scaled` <- NULL
  }
  cols <- grep("^\\.s_", names(docvars), value = TRUE)
  for (c in cols) {
    docvars[[c]] <- NULL
  }

  if (attr(x, "Sdim") == "L1") {
    ## then it is JST

    ## discard topics, only need L1_prob
    # res <- dcast(melted, .id ~ sent, value.var = "L1_prob", fun.aggregate = mean)
    res <- dcast(
      melted[, list("L1_prob" = mean(L1_prob)), by = c("sent", ".id")],
      .id ~ sent,
      value.var = "L1_prob"
    )
    res <- fn(res)

    ## recover initial ordering
    setkey(res, NULL)
    # res <- res[order(ord)]
    res <- res[match(unique(melted$.id), .id)]
    stopifnot(identical(res$.id, names(x$tokens)))

    docvars$`.sentiment` <- res$`.sentiment`
  } else {
    LIST <- lapply(
      stats::setNames(
        levels(melted$topic),
        nm = paste0(".s_", levels(melted$topic))
      ),
      function(t) {
        # L2_prob is conditional on topic; prob already includes its weight.
        fn(dcast(melted[topic == t], .id ~ sent, value.var = "L2_prob"))
      }
    )
    res <- data.table::rbindlist(LIST, idcol = "topic")
    res <- dcast(res, .id ~ topic, value.var = ".sentiment")

    ## dcast sorts the character topic labels, but theta is ordered by topic
    ## index. Restore the model's topic order before multiplying positionally.
    topic_cols <- paste0(".s_", colnames(model$theta))
    data.table::setcolorder(res, c(".id", topic_cols))

    ## recover initial ordering
    setkey(res, NULL)
    # res <- res[order(ord)]
    res <- res[match(unique(melted$.id), .id)]
    stopifnot(identical(res$.id, names(x$tokens)))

    res$.sentiment <- rowSums(as.matrix(res, rownames = ".id") * model$theta)
    data.table::setcolorder(res, c(".id", ".sentiment"))

    docvars <- utils::modifyList(docvars, res[, -".id"])
  }
  store_sentiment_docvars(x, docvars, derived = TRUE, method = method)
  message("Sentiment computed and assigned internally")

  if (include_docvars) {
    res <- docvars_with_id(x$tokens, ".sentiment")
  }

  res[]
}


#' @rdname sentopics_sentiment
#' @param value a numeric vector with one finite sentiment value per document,
#'   or `NULL` to remove sentiment.
#' @export
`sentopics_sentiment<-` <- function(x, value) {
  if (!inherits(x, "sentopicsmodel")) {
    stop(
      "Replacement of internal sentiment is only possible for topic models of package `sentopics`"
    )
  }
  if (anyNA(value)) {
    stop("NA sentiment not allowed.")
  }
  if (
    !is.null(value) &&
      (!is.numeric(value) || !is.null(dim(value)) ||
        length(value) != length(x$tokens) || any(!is.finite(value)))
  ) {
    stop("Supply one finite numeric sentiment value per document.")
  }

  # Replacement follows R's value semantics, unlike cache writes by getters.
  # Detach the cache when assigning sentiment to an extracted chain view.
  cache <- attr(x$tokens, "sentiment_cache")
  if (!is.null(cache)) {
    attr(x$tokens, "sentiment_cache") <- data.table::copy(cache)
  }

  docvars <- attr(x$tokens, "docvars")
  if (".sentiment" %in% names(docvars) && !is.null(value)) {
    message("Replacing existing '.sentiment' docvars")
  }

  # Sentiment values and their scaled counterparts are always replaced
  # together, regardless of whether a new sentiment value is provided.
  cleanup_cols <- c(
    ".sentiment_scaled",
    grep("^\\.s_", names(docvars), value = TRUE)
  )
  cleanup_cols <- cleanup_cols[cleanup_cols %in% names(docvars)]
  for (c in cleanup_cols) {
    quanteda::docvars(x$tokens, c) <- NULL
  }

  if (is.null(value)) {
    x$tokens$`.sentiment` <- NULL
  } else {
    x$tokens$`.sentiment` <- value
  }
  store_sentiment_docvars(x, attr(x$tokens, "docvars"), derived = FALSE)

  x
}

as_document_dates <- function(value) {
  dates <- as.Date(value)
  if (!length(dates) || any(!is.finite(dates))) {
    stop("Missing or invalid document dates are not allowed.", call. = FALSE)
  }
  dates
}

#' Internal date
#' @author Olivier Delmarcelle
#' @family sentopics helpers
#' @inheritParams sentopics_sentiment
#' @description Extract or replace the internal dates of a `sentopicsmodel`. The
#'   internal dates are used to create time series using the functions
#'   [sentiment_series()] or [sentiment_topics()]. Dates should be provided by
#'   using `sentopics_date(x) <- value` or by storing a '.date' docvars in
#'   the [tokens] object used to create the model.
#' @export
#'
#' @note The internal date is stored internally in the *docvars* of the topic
#'   model. This means that dates may also be accessed through the [docvars()]
#'   function, although this is discouraged.
#'
#' @return A [data.table::data.table] with `.id` and `.date` per document.
#' @examples
#' # example dataset already contains ".date" docvar
#' docvars(ECB_press_conferences_tokens)
#' # dates are automatically stored in the sentopicsmodel object
#' lda <- LDA(ECB_press_conferences_tokens)
#' sentopics_date(lda)
#'
#' # dates can be removed or modified by the assignment operator
#' sentopics_date(lda) <- NULL
#' sentopics_date(lda) <- docvars(ECB_press_conferences_tokens, ".date")
sentopics_date <- function(x, include_docvars = FALSE) {
  docvars <- quanteda::docvars(x$tokens)
  if (!".date" %in% names(docvars)) {
    stop(
      "No dates stored internally. Please add dates to the documents by either\n\t1: ensuring the presence of a '.date' docvars in the dfm or tokens object used to create the model.\n\t2: using `sentopics_date(x) <- value` to register a vector of Dates in the topic model object."
    )
  }
  dates <- as_document_dates(docvars$.date)
  if (include_docvars) {
    res <- docvars_with_id(x$tokens, ".date")
  } else {
    res <- data.table(.id = names(x$tokens), .date = dates)
  }
  res[]
}
#' @rdname sentopics_date
#' @param value a `Date`-coercible vector of dates to input into the model.
#' @export
`sentopics_date<-` <- function(x, value) {
  if (!inherits(x, "sentopicsmodel")) {
    stop(
      "Replacement of internal date is only possible for topic models of package `sentopics`"
    )
  }
  if (!is.null(value)) {
    value <- as_document_dates(value)
  }

  docvars <- attr(x$tokens, "docvars")
  if (".date" %in% names(docvars) & !is.null(value)) {
    message("Replacing existing '.date' docvars")
  }

  x$tokens$`.date` <- value

  # Scaling with new dates must not update the parent chain's cache.
  attr(x$tokens, "sentiment_cache") <- NULL
  cols <- sentiment_columns(docvars)
  scaled <- cols[endsWith(cols, "_scaled")]
  if (length(scaled)) {
    quanteda::docvars(x$tokens, scaled) <- NULL
  }

  x
}


#' Setting topic or sentiment labels
#'
#' @author Olivier Delmarcelle
#' @family sentopics helpers
#' @inheritParams sentopics_sentiment
#' @description Extract or replace the labels of a `sentopicsmodel`. The replaced
#'   labels will appear in most functions dealing with the output of the
#'   `sentopicsmodel`.
#' @param flat if FALSE, return a list of dimension labels instead of a
#'   character vector.
#' @export
#' @seealso [merge_topics()]
#' @return a character vector of topic/sentiment labels, or a named list
#'   of labels by dimension if `flat = FALSE`.
#' @examples
#' # by default, sentopics_labels() generate standard topic names
#' lda <- LDA(ECB_press_conferences_tokens)
#' sentopics_labels(lda)
#'
#' # to change labels, a named list must be provided
#' sentopics_labels(lda) <- list(
#'   topic = paste0("superTopic", seq_len(summary(lda)$K))
#' )
#' sentopics_labels(lda)
#'
#' # using NULL remove labels
#' sentopics_labels(lda) <- NULL
#' sentopics_labels(lda)
#'
#' # also works for JST/rJST models
#' jst <- JST(ECB_press_conferences_tokens)
#' sentopics_labels(jst) <- list(
#'   topic = paste0("superTopic", seq_len(summary(jst)$K)),
#'   sentiment = c("negative", "neutral", "positive")
#' )
#' sentopics_labels(jst)
#'
#' # setting flat = FALSE return a list or labels for each dimension
#' sentopics_labels(jst, flat = FALSE)
sentopics_labels <- function(x, flat = TRUE) {
  res <- create_labels(x, flat = flat)
  if (!flat) {
    params <- sentopicsmodel_params(x)
    dimension_names <- c(L1 = params$L1_name, L2 = params$L2_name)
    names(res) <- unname(dimension_names[names(res)])
  }
  res
}
#' @rdname sentopics_labels
#' @param value a list of future labels for the topic model. The list should be
#'   named and contain a character vector for each dimension to label. Labels
#'   must be unique within each dimension. For rJST, topic labels cannot end
#'   in `_scaled`, which identifies scaled sentiment columns.
#' @export
`sentopics_labels<-` <- function(x, value) {
  if (!is.null(value) && !is.list(value)) {
    stop("Labels must be supplied as a named list.")
  }
  if (length(setdiff(names(value), c("topic", "sentiment"))) > 0) {
    stop("List should only contain named components 'topic' or 'sentiment'.")
  }
  params <- sentopicsmodel_params(x)
  old_sentiments <- levels(x$vocabulary$lexicon)
  original <- attr(x$vocabulary, "original_sentiments")
  old_topics <- if (params$Sdim == "L2" && !inherits(x, "LDA")) {
    create_labels(x, "rJST", flat = FALSE)$L1
  }
  if (is.null(value)) {
    attr(x, "labels") <- NULL
    if (!is.null(original)) {
      levels(x$vocabulary$lexicon) <- original
      attr(x$vocabulary, "original_sentiments") <- NULL
    }
  } else if (!length(value)) {
    warning("Empty input, nothing is replaced.")
  } else if (is.null(names(value))) {
    warning("Input list should be named.")
  }

  for (layer in c("L1", "L2")) {
    field <- params[[paste0(layer, "_name")]]
    if (!field %in% names(value)) next
    labels <- value[[field]]
    if (length(labels) != params[[layer]]) {
      stop("The number of ", field, " labels should match the number of ",
           field, "s.")
    }
    check_unique_labels(labels, field)
    if (field == "topic" && !is.null(old_topics)) {
      check_rJST_topic_labels(labels)
    }
    if (layer == params$Sdim && !identical(unname(labels), old_sentiments)) {
      if (anyNA(labels)) {
        stop("Sentiment labels must be non-missing.")
      }
      if (is.null(original)) {
        attr(x$vocabulary, "original_sentiments") <- old_sentiments
      }
      levels(x$vocabulary$lexicon) <- labels
    }
    attr(x, "labels")[[layer]] <- labels
  }

  x <- fit(x, 0, displayProgress = FALSE)
  polarity <- c("positive", "negative")
  if (!identical(match(polarity, old_sentiments),
                 match(polarity, levels(x$vocabulary$lexicon)))) {
    x <- invalidate_model_sentiment(x)
  }

  # Topic labels also identify the raw and scaled rJST sentiment columns.
  docvars <- attr(x$tokens, "docvars")
  if (!is.null(old_topics) && any(startsWith(names(docvars), ".s_"))) {
    old_columns <- paste0(".s_", old_topics)
    new_columns <- paste0(".s_", create_labels(x, "rJST", flat = FALSE)$L1)
    docvar_names <- names(docvars)

    for (suffix in c("", "_scaled")) {
      idx <- match(paste0(old_columns, suffix), docvar_names)
      matched <- !is.na(idx)
      docvar_names[idx[matched]] <- paste0(new_columns[matched], suffix)
    }

    names(docvars) <- docvar_names
    store_sentiment_docvars(x, docvars)
  }

  x
}


check_series_packages <- function(fn, period, rolling_window, as.xts,
                                  plot = FALSE, plot_ridgelines = FALSE) {
  if (period == "identity") {
    return(invisible(NULL))
  }
  packages <- c(
    if (rolling_window > 1) "zoo",
    if (as.xts) "xts",
    if (!isFALSE(plot)) "ggplot2",
    if (!isFALSE(plot) && plot_ridgelines) "ggridges"
  )
  if (!length(packages)) {
    return(invisible(NULL))
  }
  mis <- missingSuggets(packages)
  if (length(mis) > 0) {
    stop(
      "Suggested packages are missing for the ", fn, " function.\n",
      "Please install first the following packages: ",
      paste0(mis, collapse = ", "),
      ".\n",
      "Install command: install.packages(",
      deparse(mis),
      ")"
    )
  }
}

#' Compute a sentiment time series
#'
#' @family series functions
#' @inheritParams sentiment_topics
#'
#' @param x a [LDA()], [JST()] or [rJST()] model populated with internal dates
#'   and sentiment supplied by the user or computed by [sentopics_sentiment()].
#' @param period the period over which to average document sentiment. Choose
#'   `"year"`, `"quarter"`, `"month"` or `"day"`. Use [sentopics_sentiment()]
#'   for individual document scores.
#'
#' @description Compute a sentiment time series based on the internal sentiment
#'   and dates of a `sentopicsmodel`. The time series computation supports
#'   multiple sampling period and optionally allow computing a moving average.
#'
#' @section Side effects:
#'   With `scale = TRUE`, this function deliberately stores `.sentiment_scaled`
#'   and any `.s_*_scaled` document variables on the input model, using the
#'   normalization parameters of the returned series. These document-level
#'   values are reused by [sentiment_breakdown()] and [sentiment_topics()].
#'   With `scale = FALSE`, no scaled values are stored; [sentopics_sentiment()]
#'   can still cache raw sentiment when it is first computed. Use
#'   [data.table::copy()] to obtain an independent model when its cached metadata
#'   must remain unchanged.
#'
#' @return A time series of sentiment, stored as an [xts::xts] or
#'   [data.table::data.table].
#' @export
#' @seealso [sentopics_sentiment()], [sentopics_date()]
#' @examples
#' \donttest{
#' lda <- LDA(ECB_press_conferences_tokens)
#' scores <- compute_PicaultRenault_scores(ECB_press_conferences)
#' sentopics_sentiment(lda) <- scores[names(tokens(lda)), "EC"]
#' series <- sentiment_series(lda, period = "month")
#'
#' # JST and rJST models can use computed sentiment from the sentiment layer,
#' # but the model must be estimated first.
#' rjst <- rJST(ECB_press_conferences_tokens, lexicon = LoughranMcDonald)
#' rjst <- fit(rjst, 10)
#' sentiment_series(rjst)
#'
#' # note the presence of both raw and scaled sentiment values
#' # in the initial object
#' sentopics_sentiment(lda)
#' sentopics_sentiment(rjst)
#' }
sentiment_series <- function(
  x,
  period = c("year", "quarter", "month", "day"),
  rolling_window = 1,
  scale = TRUE,
  scaling_period = c("1900-01-01", "2099-12-31"),
  as.xts = TRUE,
  ...
) {
  ## CMD check
  .date <- .sentiment <- sentiment <- NULL

  period <- match.arg(period)

  check_series_packages("sentiment_series", period, rolling_window, as.xts)

  res <- cbind(
    sentopics_sentiment(x, quiet = TRUE),
    sentopics_date(x)
  )
  ## TODO: maybe expand to multiple columns?
  # res <- res[, lapply(.SD, mean),
  #            keyby = list(date = floor_date(.date, period)),
  #            .SDcols = ".sentiment"]
  res <- res[,
    list(sentiment = mean(.sentiment)),
    keyby = list(date = floor_date(.date, period))
  ]

  if (rolling_window > 1) {
    ## Store existing dates
    idx <- res$date
    ## Fill empty periods
    res <- merge(
      data.table(date = seq(min(res$date), max(res$date), by = period)),
      res,
      by = "date",
      all.x = TRUE
    )

    ## Set default parameter for rolling
    dots <- list(...)
    if (is.null(dots$FUN)) {
      dots$FUN <- mean
    }
    if (is.null(dots$na.rm)) {
      dots$na.rm <- TRUE
    }
    if (is.null(dots$fill)) {
      dots$fill <- NA
    }
    if (is.null(dots$align)) {
      dots$align <- "right"
    }

    # res <- res[, list(date, sentiment = zoo::rollapply(sentiment, rolling_window, FUN = FUN, na.rm = na.rm, fill = fill, align = align, ...))]
    res <- res[, list(
      date,
      sentiment = do.call(
        zoo::rollapply,
        c(
          list(data = sentiment, width = rolling_window),
          dots
        )
      )
    )]

    res <- res[date %in% idx]
  }

  if (scale) {
    if (nrow(res) < 2) {
      stop(
        "At least two periods are required to scale the series. ",
        "Use a wider date range, a shorter period or scale = FALSE."
      )
    }
    ## Set default parameter for scaling
    dots <- list(...)
    na.rm <- if (is.null(dots$na.rm)) TRUE else dots$na.rm
    trim <- if (is.null(dots$trim)) 0 else dots$trim
    params <- res[
      date >= scaling_period[1] & date <= scaling_period[2],
      c(
        sigma = stats::sd(sentiment, na.rm = na.rm),
        mu = mean(sentiment, na.rm = na.rm, trim = trim)
      )
    ]

    if (!all(is.finite(params)) || params["sigma"] == 0) {
      stop("Could not scale sentiment", call. = FALSE)
    }
    res[, sentiment := (sentiment - params["mu"]) / params["sigma"]]
    ## Add scaled sentiment at the document level by reference
    {
      docvars <- attr(x$tokens, "docvars")
      docvars$`.sentiment_scaled` <- (docvars$`.sentiment` - params["mu"]) /
        params["sigma"]

      ## dealing with multiple values for rJST
      idx <- grepl("^\\.s_", names(docvars), perl = TRUE) &
        !grepl("_scaled$", names(docvars), perl = TRUE)
      if (any(idx)) {
        idx <- names(docvars)[idx]
        for (s in idx) {
          docvars[[paste0(s, "_scaled")]] <- (docvars[[s]] - params["mu"]) /
            params["sigma"]
        }
      }

      ## putting back the results in docvars
      store_sentiment_docvars(x, docvars)
    }
  }

  # res <- res[, list(s = mean(s)), by = list(date = floor_date(res[[date_docvar]], period))]
  if (as.xts) {
    res <- xts::as.xts(res, dateFormat = "Date")
  }

  if (scale) {
    data.table::setattr(res, "scaling_parameters", params)
  }
  res[]
}


#' Breakdown the sentiment into topical components
#'
#' @family series functions
#' @inheritParams sentiment_topics
#'
#' @description Break down the sentiment series obtained with
#'   [sentiment_series()] into topical components. Sentiment is broken down at
#'   the document level using estimated topic proportions, then processed to
#'   create a time series and its components.
#'
#' @return A time series of sentiment, stored as an [xts::xts] object or as a
#'   [data.table::data.table]. `plot_sentiment_breakdown()` returns a `ggplot`.
#' @export
#'
#' @details The sentiment is broken down at the document level assuming the
#'   following composition: \deqn{s = \sum^K_{i=1} s_i \times \theta_i}, where
#'   \eqn{s_i} is the sentiment of topic i and \eqn{\theta_i} the proportion of
#'   topic i in a given document. For an LDA model, the sentiment of each topic
#'   is considered equal to the document sentiment (i.e. \eqn{s_i = s \forall i
#'   \in K}). The topical sentiment attention, defined by \eqn{s*_i = s_i \times
#'   \theta_i} represent the effective sentiment conveyed by a topic in a
#'   document. The topical sentiment attention of all documents in a period are
#'   averaged to compute the breakdown of the sentiment time series.
#' @seealso [sentopics_sentiment()], [sentopics_date()]
#' @examples
#' \donttest{lda <- LDA(ECB_press_conferences_tokens)
#' lda <- fit(lda, 100)
#' scores <- compute_PicaultRenault_scores(ECB_press_conferences)
#' sentopics_sentiment(lda) <- scores[names(tokens(lda)), "EC"]
#' sentiment_breakdown(lda)
#'
#' # plot shortcut
#' plot_sentiment_breakdown(lda)
#'
#' # also available for rJST models (with topic-level sentiment)
#' rjst <- rJST(ECB_press_conferences_tokens, lexicon = LoughranMcDonald)
#' rjst <- fit(rjst, 100)
#' sentopics_sentiment(rjst) # compute sentiment
#' plot_sentiment_breakdown(rjst)}
sentiment_breakdown <- function(
  x,
  period = c("year", "quarter", "month", "day", "identity"),
  rolling_window = 1,
  scale = TRUE,
  scaling_period = c("1900-01-01", "2099-12-31"),
  plot = c(FALSE, TRUE, "silent"),
  as.xts = TRUE,
  ...
) {
  ## CMD check
  .id <- .date <- .sentiment <- .sentiment_scaled <- sentiment <- value <-
    variable <- width <- Topic <- date_center <- theta <- s <- ..cols <-
      prob <- NULL

  if (!inherits(x, c("LDA", "rJST"))) {
    stop("`sentiment_breakdown` is only implemented for LDA and rJST models.")
  }

  period <- match.arg(period)
  plot <- as.character(plot)
  plot <- match.arg(plot)
  plot <- as.logical(plot)

  check_series_packages(
    "sentiment_breakdown", period, rolling_window, as.xts, plot
  )

  # proportions <- dcast(melt(x), .id ~ topic, value.var = "prob", fun.aggregate = sum)
  proportions <- dcast(
    melt(x)[, list(prob = sum(prob)), by = c("topic", ".id")],
    .id ~ topic,
    value.var = "prob"
  )

  if (scale & period != "identity") {
    invisible(sentiment_series(
      x,
      period = period,
      rolling_window = rolling_window,
      scale = scale,
      scaling_period = scaling_period,
      as.xts = FALSE,
      ...
    ))
    tmp_sent <- sentopics_sentiment(x, quiet = TRUE)
    cols <- grepl("^\\.s", names(tmp_sent)) & grepl("_scaled$", names(tmp_sent))
    cols <- names(tmp_sent)[cols]
    tmp_sent <- eval(substitute(
      tmp_sent[, c(".id", ..cols)],
      list(..cols = cols)
    ))
    # TODO: re-activate once data.table 1.14.3 is released.
    # tmp_sent <- tmp_sent[, c(".id", ..cols), env = I(list(..cols = cols))]
    names(tmp_sent) <- gsub(
      "(^\\.(?!id))|(_scaled$)",
      "",
      names(tmp_sent),
      perl = TRUE
    )
  } else {
    tmp_sent <- sentopics_sentiment(x, quiet = TRUE)
    cols <- grepl("^\\.s", names(tmp_sent)) &
      !grepl("_scaled$", names(tmp_sent))
    cols <- names(tmp_sent)[cols]
    tmp_sent <- eval(substitute(
      tmp_sent[, c(".id", ..cols)],
      list(..cols = cols)
    ))
    # TODO: re-activate once data.table 1.14.3 is released.
    # tmp_sent <- tmp_sent[, c(".id", ..cols), env = I(list(..cols = cols))]
    names(tmp_sent) <- gsub(
      "(^\\.(?!id))|(_scaled$)",
      "",
      names(tmp_sent),
      perl = TRUE
    )
  }

  proportions <- merge(
    merge(
      sentopics_date(x),
      tmp_sent,
      by = ".id",
      sort = FALSE
    ),
    proportions,
    by = ".id",
    sort = FALSE
  )

  ## early return
  if (period == "identity") {
    sCols <- names(proportions)[grepl("^s_", names(proportions))]
    if (length(sCols) == 0) {
      sCols <- "sentiment"
    }
    thetaCols <- sentopics_labels(x, flat = FALSE)[["topic"]]
    breakdown <- eval(substitute(
      proportions[, c(
        list(.id = .id, date = .date, sentiment = sentiment),
        mapply(
          function(s_i, theta_i) s_i * theta_i,
          theta_i = .SD[, theta],
          s_i = .SD[, s],
          SIMPLIFY = FALSE
        )
      )],
      list(s = sCols, theta = thetaCols)
    ))
    # TODO: re-activate once data.table 1.14.3 is released.
    # breakdown <- proportions[, c(
    #   list(.id = .id, date = .date, sentiment = sentiment),
    #   mapply(function(s_i, theta_i) s_i * theta_i,
    #          theta_i = .SD[, theta], s_i = .SD[, s],
    #          SIMPLIFY = FALSE)),
    #   env = I(list( s = sCols, theta = thetaCols))]
    return(breakdown)
  }

  if (length(tmp_sent) <= 2) {
    ## then there is only one sentiment column
    if (inherits(x, "rJST")) {
      warning(
        "Sentiment for the rJST model comes from an external source. This means that the sentiment layer of the model is ignored. Was it really your intent? Perhaps should you run `sentopics_sentiment(x, override = TRUE)` on the model before calling this function, or instead remove the sentiment layer by using an LDA model."
      )
    }
    breakdown <- proportions[,
      c(
        list(sentiment = mean(sentiment)),
        lapply(.SD, function(x) mean(x * sentiment))
      ),
      .SDcols = -c(".id", ".date", "sentiment"),
      by = list(date = floor_date(.date, period))
    ]
  } else {
    ## deal with topical sentiment values (rJST)
    sCols <- names(proportions)[grepl("^s_", names(proportions))]
    thetaCols <- sentopics_labels(x, flat = FALSE)[["topic"]]
    breakdown <- eval(substitute(
      proportions[,
        c(
          list(sentiment = mean(sentiment)),
          mapply(
            function(s_i, theta_i) mean(s_i * theta_i),
            theta_i = .SD[, theta],
            s_i = .SD[, s],
            SIMPLIFY = FALSE
          )
        ),
        by = list(date = floor_date(.date, period))
      ],
      list(s = sCols, theta = thetaCols)
    ))
    # TODO: re-activate once data.table 1.14.3 is released.
    # breakdown <- proportions[, c(list(sentiment = mean(sentiment)),
    #                              mapply(function(s_i, theta_i) mean(s_i * theta_i),
    #                                     theta_i = .SD[, theta], s_i = .SD[, s],
    #                                     SIMPLIFY = FALSE)),
    #                          by = list(date = floor_date(.date, period)),
    #                          env = I(list( s = sCols, theta = thetaCols))]
  }

  breakdown <- breakdown[order(date)]

  ## quick check
  if (
    !isTRUE(all.equal(
      breakdown$sentiment - rowSums(breakdown[, -c("date", "sentiment")]),
      rep(0, nrow(breakdown))
    ))
  ) {
    stop(
      "Computation of breakdown failed. Please contact the author of the package to report the issue."
    )
  }

  if (rolling_window > 1) {
    ## Store existing dates
    idx <- breakdown$date
    ## Fill empty periods
    breakdown <- merge(
      data.table(
        date = seq(min(breakdown$date), max(breakdown$date), by = period)
      ),
      breakdown,
      by = "date",
      all.x = TRUE
    )

    ## Set default parameter for rolling
    dots <- list(...)
    if (is.null(dots$FUN)) {
      dots$FUN <- mean
    }
    if (is.null(dots$na.rm)) {
      dots$na.rm <- TRUE
    }
    if (is.null(dots$fill)) {
      dots$fill <- NA
    }
    if (is.null(dots$align)) {
      dots$align <- "right"
    }

    cols <- setdiff(names(breakdown), c("date"))
    breakdown[,
      (cols) := lapply(.SD, function(col) {
        do.call(
          zoo::rollapply,
          c(
            list(data = col, width = rolling_window),
            dots
          )
        )
      }),
      .SDcols = cols
    ]

    breakdown <- breakdown[date %in% idx]
  }

  ## Prepare plot
  if (!isFALSE(plot)) {
    ## Store existing dates
    idx <- breakdown$date
    ## Fill empty periods
    breakdown <- merge(
      data.table(
        date = seq(min(breakdown$date), max(breakdown$date), by = period)
      ),
      breakdown,
      by = "date",
      all.x = TRUE
    )

    plot_data <- breakdown[, lapply(.SD, nafill, type = "locf")]
    plot_data <- stats::na.omit(melt(
      plot_data,
      id.vars = "date",
      variable.name = "Topic"
    ))
    plot_data[, width := days_period(date, period)]
    plot_data[,
      date_center := as.POSIXct(date) + as.difftime(width / 2, units = "days")
    ]

    p_breakdown <- ggplot2::ggplot(
      plot_data[Topic != "sentiment"],
      ggplot2::aes(x = date_center, y = value, fill = Topic)
    ) +
      ggplot2::geom_col(
        alpha = .8,
        position = ggplot2::position_stack(reverse = TRUE),
        width = plot_data[Topic != "sentiment"]$width * 24 * 60 * 60
      ) +
      ggplot2::geom_line(
        data = plot_data[Topic == "sentiment"],
        ggplot2::aes(x = date_center, y = value, group = 1L),
        inherit.aes = FALSE,
        linewidth = .8
      ) +
      ggplot2::scale_fill_manual(values = make_colors(x, "L1")) +
      ggplot2::ylab("Sentiment") +
      ggplot2::xlab("Date") +
      ggplot2::guides(fill = ggplot2::guide_legend(reverse = TRUE)) +
      # scale_x_date(name = "Date", date_breaks = "1 month", date_labels = "%B") +
      # theme_classic(base_size = 12) +
      # theme(legend.position = "bottom") +
      ggplot2::ggtitle("Sentiment breakdown")
    if (isTRUE(plot)) {
      print(p_breakdown)
    }
    breakdown <- breakdown[date %in% idx]
  }

  if (as.xts) {
    breakdown <- xts::as.xts(breakdown, dateFormat = "Date")
  }

  if (!isFALSE(plot)) {
    attr(breakdown, "plot") <- p_breakdown
  }

  breakdown
}
#' @rdname sentiment_breakdown
#' @export
plot_sentiment_breakdown <- function(
  x,
  period = c("year", "quarter", "month", "day"),
  rolling_window = 1,
  scale = TRUE,
  scaling_period = c("1900-01-01", "2099-12-31"),
  ...
) {
  period <- match.arg(period)
  res <- sentiment_breakdown(
    x,
    period,
    rolling_window,
    scale,
    scaling_period,
    plot = "silent",
    as.xts = FALSE,
    ...
  )
  attr(res, "plot")
}

#' Compute time series of topical sentiments
#'
#' @family series functions
#'
#' @description Derive topical time series of sentiment from a [LDA()] or
#'   [rJST()] model. The time series are created by leveraging on estimated
#'   topic proportions and internal sentiment (for `LDA` models) or topical
#'   sentiment (for `rJST` models).
#'
#' @param x a fitted [LDA()] or [rJST()] model with internal dates and sentiment
#'   supplied by the user or computed by [sentopics_sentiment()].
#' @param period the sampling period for aggregation. With `period = "identity"`,
#'   return a `data.table` with `.id`, `date` and unscaled document-level values.
#'   The plotting functions only accept calendar periods.
#' @param rolling_window if greater than 1, determines the rolling window to
#'   compute a moving average. Rolling windows span a fixed number of
#'   calendar periods, even when observations are unevenly spaced.
#' @param scale if `TRUE`, scale all scores using the mean and standard deviation
#'   of the overall sentiment series. This argument also has the side effect
#'   of attaching scaled sentiment values as *docvars* to the input object with
#'   the `_scaled` suffix.
#' @param scaling_period the date range used to estimate the mean and standard
#'   deviation for scaling. The transformation applies to the full series.
#' @param plot if `TRUE`, prints a plot of the time series and attaches it as an
#'   attribute to the returned object. If `'silent'`, do not print the plot but
#'   still attaches it as an attribute.
#' @param plot_ridgelines if `TRUE`, time series are plotted as ridgelines.
#'   Requires `ggridges` package installed. If `FALSE`, the plot will use only
#'   standards `ggplot2` functions. If the argument is missing and the package
#'   `ggridges` is not installed, this will quietly switch to a `ggplot2`
#'   output.
#' @param as.xts if `TRUE`, returns an [xts::xts] object. Otherwise, returns a
#'   [data.table::data.table].
#' @param ... other arguments passed on to [zoo::rollapply()] or [mean()] and
#'   [sd()].
#'   `na.rm` controls rolling summaries and scaling, not missing document-level
#'   sentiment: raw document sentiment must be complete.
#'
#' @details A topical sentiment is computed at the document level for each
#'   topic. For an LDA model, the sentiment of each topic is considered equal to
#'   the document sentiment (i.e. \eqn{s_i = s \forall i \in K}). For a rJST
#'   model, these result from the proportions in the sentiment layer under each
#'   topic. To compute the topical time series, the topical sentiment of all
#'   documents in a period are aggregated according to their respective topic
#'   proportion. For example, for a given topic, the topical sentiment in period
#'   \eqn{t} is computed using: \deqn{s_t = \frac{\sum_{d = 1}^D s_d \times
#'   \theta_d}{\sum_{d = 1}^D \theta_d}}, where \eqn{s_d} is the sentiment of
#'   the topic in document d and \eqn{\theta_d} the topic proportion in a
#'   document d.
#'
#'   With `period = "identity"`, the function returns topic-weighted sentiment
#'   contributions for each document: \eqn{s_d \times \theta_d}. These values
#'   are returned before aggregation and division by the sum of topic
#'   proportions.
#' @seealso [sentopics_sentiment()], [sentopics_date()]
#' @return an [xts::xts] or [data.table::data.table] of topical sentiments.
#'   `plot_sentiment_topics()` returns a `ggplot`.
#' @export
#' @examples
#' \donttest{lda <- LDA(ECB_press_conferences_tokens)
#' lda <- fit(lda, 100)
#' scores <- compute_PicaultRenault_scores(ECB_press_conferences)
#' sentopics_sentiment(lda) <- scores[names(tokens(lda)), "EC"]
#' sentiment_topics(lda)
#'
#' # plot shortcut
#' plot_sentiment_topics(lda, period = "month", rolling_window = 3)
#' # with or without ridgelines
#' plot_sentiment_topics(lda, period = "month", plot_ridgelines = FALSE)
#'
#' # also available for rJST models with internal sentiment computation
#' rjst <- rJST(ECB_press_conferences_tokens, lexicon = LoughranMcDonald)
#' rjst <- fit(rjst, 100)
#' sentopics_sentiment(rjst)
#' sentiment_topics(rjst)}
sentiment_topics <- function(
  x,
  period = c("year", "quarter", "month", "day", "identity"),
  rolling_window = 1,
  scale = TRUE,
  scaling_period = c("1900-01-01", "2099-12-31"),
  plot = c(FALSE, TRUE, "silent"),
  plot_ridgelines = TRUE,
  as.xts = TRUE,
  ...
) {
  ## CMD check
  .id <- .date <- .sentiment <- .sentiment_scaled <- sentiment <- value <-
    variable <- theta <- s <- ..cols <- prob <- NULL

  if (!inherits(x, c("LDA", "rJST"))) {
    stop("`sentiment_topics` is only implemented for LDA and rJST models.")
  }

  period <- match.arg(period)
  plot <- as.character(plot)
  plot <- match.arg(plot)
  plot <- as.logical(plot)

  if (period != "identity" && !isFALSE(plot) && missing(plot_ridgelines)) {
    plot_ridgelines <- !length(missingSuggets("ggridges"))
  }
  check_series_packages(
    "sentiment_topics", period, rolling_window, as.xts, plot, plot_ridgelines
  )

  # proportions <- dcast(melt(x), .id ~ topic, value.var = "prob", fun.aggregate = sum)
  proportions <- dcast(
    melt(x)[, list(prob = sum(prob)), by = c("topic", ".id")],
    .id ~ topic,
    value.var = "prob"
  )

  if (scale & period != "identity") {
    invisible(sentiment_series(
      x,
      period = period,
      rolling_window = rolling_window,
      scale = scale,
      scaling_period = scaling_period,
      as.xts = FALSE,
      ...
    ))
    tmp_sent <- sentopics_sentiment(x, quiet = TRUE)
    cols <- grepl("^\\.s", names(tmp_sent)) & grepl("_scaled$", names(tmp_sent))
    cols <- names(tmp_sent)[cols]
    tmp_sent <- eval(substitute(
      tmp_sent[, c(".id", ..cols)],
      list(..cols = cols)
    ))
    # TODO: re-activate once data.table 1.14.3 is released.
    # tmp_sent <- tmp_sent[, c(".id", ..cols), env = I(list(..cols = cols))]
    names(tmp_sent) <- gsub(
      "(^\\.(?!id))|(_scaled$)",
      "",
      names(tmp_sent),
      perl = TRUE
    )
  } else {
    tmp_sent <- sentopics_sentiment(x, quiet = TRUE)
    cols <- grepl("^\\.s", names(tmp_sent)) &
      !grepl("_scaled$", names(tmp_sent))
    cols <- names(tmp_sent)[cols]
    tmp_sent <- eval(substitute(
      tmp_sent[, c(".id", ..cols)],
      list(..cols = cols)
    ))
    # TODO: re-activate once data.table 1.14.3 is released.
    # tmp_sent <- tmp_sent[, c(".id", ..cols), env = I(list(..cols = cols))]
    names(tmp_sent) <- gsub(
      "(^\\.(?!id))|(_scaled$)",
      "",
      names(tmp_sent),
      perl = TRUE
    )
  }

  proportions <- merge(
    merge(
      sentopics_date(x),
      tmp_sent,
      by = ".id",
      sort = FALSE
    ),
    proportions,
    by = ".id",
    sort = FALSE
  )

  ## early return
  if (period == "identity") {
    sCols <- names(proportions)[grepl("^s_", names(proportions))]
    if (length(sCols) == 0) {
      sCols <- "sentiment"
    }
    thetaCols <- sentopics_labels(x, flat = FALSE)[["topic"]]
    topical_sent <- eval(substitute(
      proportions[, c(
        list(.id = .id, date = .date),
        mapply(
          function(s_i, theta_i) s_i * theta_i,
          theta_i = .SD[, theta],
          s_i = .SD[, s],
          SIMPLIFY = FALSE
        )
      )],
      list(s = sCols, theta = thetaCols)
    ))
    # TODO: re-activate once data.table 1.14.3 is released.
    # topical_sent <- proportions[, c(
    #   list(.id = .id, date = .date),
    #   mapply(function(s_i, theta_i) s_i * theta_i,
    #          theta_i = .SD[, theta], s_i = .SD[, s],
    #          SIMPLIFY = FALSE)),
    #   env = I(list( s = sCols, theta = thetaCols))]
    return(topical_sent)
  }

  if (length(tmp_sent) <= 2) {
    ## then there is only one sentiment column
    if (inherits(x, "rJST")) {
      warning(
        "Sentiment for the rJST model comes from an external source. This means that the sentiment layer of the model is ignored. Was it really your intent? Perhaps should you run `sentopics_sentiment(x, override = TRUE)` on the model before calling this function, or instead remove the sentiment layer by using an LDA."
      )
    }
    topical_sent <- proportions[,
      c(lapply(.SD, function(w) sum(w * sentiment) / sum(w))),
      .SDcols = -c(".id", ".date", "sentiment"),
      by = list(date = floor_date(.date, period))
    ]
  } else {
    ## deal with topical sentiment values (rJST)
    sCols <- names(proportions)[grepl("^s_", names(proportions))]
    thetaCols <- sentopics_labels(x, flat = FALSE)[["topic"]]
    topical_sent <- eval(substitute(
      proportions[,
        mapply(
          function(s_i, theta_i) sum(s_i * theta_i) / sum(theta_i),
          theta_i = .SD[, theta],
          s_i = .SD[, s],
          SIMPLIFY = FALSE
        ),
        by = list(date = floor_date(.date, period))
      ],
      list(s = sCols, theta = thetaCols)
    ))
    # TODO: re-activate once data.table 1.14.3 is released.
    # topical_sent <- proportions[, mapply(function(s_i, theta_i) sum(s_i * theta_i) / sum(theta_i),
    #                                      theta_i = .SD[, theta], s_i = .SD[, s],
    #                                      SIMPLIFY = FALSE),
    #                             by = list(date = floor_date(.date, period)),
    #                             env = I(list( s = sCols, theta = thetaCols))]
  }

  topical_sent <- topical_sent[order(date)]

  if (rolling_window > 1) {
    ## Store existing dates
    idx <- topical_sent$date
    ## Fill empty periods
    topical_sent <- merge(
      data.table(
        date = seq(min(topical_sent$date), max(topical_sent$date), by = period)
      ),
      topical_sent,
      by = "date",
      all.x = TRUE
    )

    ## Set default parameter for rolling
    dots <- list(...)
    if (is.null(dots$FUN)) {
      dots$FUN <- mean
    }
    if (is.null(dots$na.rm)) {
      dots$na.rm <- TRUE
    }
    if (is.null(dots$fill)) {
      dots$fill <- NA
    }
    if (is.null(dots$align)) {
      dots$align <- "right"
    }

    cols <- setdiff(names(topical_sent), c("date"))
    topical_sent[,
      (cols) := lapply(.SD, function(col) {
        do.call(
          zoo::rollapply,
          c(
            list(data = col, width = rolling_window),
            dots
          )
        )
      }),
      .SDcols = cols
    ]

    topical_sent <- topical_sent[date %in% idx]
  }

  ## Prepare plot
  if (!isFALSE(plot)) {
    plot_data <- topical_sent[, lapply(.SD, nafill, type = "locf")]
    plot_data <- stats::na.omit(melt(plot_data, id.vars = "date"))

    if (plot_ridgelines) {
      plot_data <- plot_data[, list(
        date,
        value = value / max(abs(value)),
        variable
      )]

      p_topical_sent <-
        ggplot2::ggplot(
          plot_data,
          ggplot2::aes(
            date,
            height = value,
            y = variable,
            group = variable,
            fill = variable
          )
        ) +
        ggridges::geom_ridgeline(min_height = -100, scale = 1 / 2) +
        ggplot2::scale_fill_manual(values = make_colors(x, "L1")) +
        # ggplot2::scale_x_date(expand = c(0,0)) +
        ggplot2::guides(fill = "none") +
        ggplot2::ylab("Topical sentiment") +
        ggplot2::xlab("Date")
    } else {
      p_topical_sent <-
        ggplot2::ggplot(
          plot_data,
          ggplot2::aes(date, value, color = variable)
        ) +
        ggplot2::geom_line(linewidth = 1.5) +
        # ggplot2::guides(color = ggplot2::guide_legend(reverse = TRUE, title = "Topic")) +
        ggplot2::guides(color = "none") +
        ggplot2::scale_color_manual(values = make_colors(x, "L1")) +
        # ggplot2::scale_y_continuous(expand = c(0,0), labels = function(breaks) sprintf("%.f%%", breaks * 100) ) +
        ggplot2::scale_x_date(expand = c(0, 0)) +
        ggplot2::ylab("Topical sentiment") +
        ggplot2::xlab("Date") +
        ggplot2::facet_wrap(. ~ variable)
    }

    if (isTRUE(plot)) print(p_topical_sent)
  }

  if (as.xts) {
    topical_sent <- xts::as.xts(topical_sent, dateFormat = "Date")
  }

  if (!isFALSE(plot)) {
    attr(topical_sent, "plot") <- p_topical_sent
  }

  topical_sent
}
#' @rdname sentiment_topics
#' @export
plot_sentiment_topics <- function(
  x,
  period = c("year", "quarter", "month", "day"),
  rolling_window = 1,
  scale = TRUE,
  scaling_period = c("1900-01-01", "2099-12-31"),
  plot_ridgelines = TRUE,
  ...
) {
  period <- match.arg(period)
  if (missing(plot_ridgelines)) {
    plot_ridgelines <- !length(missingSuggets("ggridges"))
  }
  res <- sentiment_topics(
    x,
    period,
    rolling_window,
    scale,
    scaling_period,
    plot_ridgelines,
    plot = "silent",
    as.xts = FALSE,
    ...
  )
  attr(res, "plot")
}

#' Compute the topic or sentiment proportion time series
#'
#' @family series functions
#' @inheritParams sentiment_topics
#'
#' @param x a fitted [LDA()], [JST()] or [rJST()] model with internal dates.
#' @param ... arguments passed to [zoo::rollapply()] when `rolling_window > 1`.
#' @param complete if FALSE, only compute proportions at the upper level of the
#'   topic model hierarchy (topics for [rJST] and sentiment for [JST]). No
#'   effect on [LDA] models.
#'
#' @description Aggregate the topical or sentiment proportions at the document
#'   level into time series.
#'
#' @return A time series of proportions, stored as an [xts::xts] object or as a
#'   [data.table::data.table]. `plot_proportion_topics()` returns a `ggplot`.
#' @export
#'
#' @seealso [sentopics_date()]
#' @examples
#' \donttest{lda <- LDA(ECB_press_conferences_tokens)
#' lda <- fit(lda, 100)
#' proportion_topics(lda)
#'
#' # plot shortcut
#' plot_proportion_topics(lda, period = "month", rolling_window = 3)
#' # with or without ridgelines
#' plot_proportion_topics(lda, period = "month", plot_ridgelines = FALSE)
#'
#' # also available for rJST and JST models
#' jst <- JST(ECB_press_conferences_tokens, lexicon = LoughranMcDonald)
#' jst <- fit(jst, 100)
#' # including both layers
#' proportion_topics(jst)
#' # or not
#' proportion_topics(jst, complete = FALSE)}
proportion_topics <- function(
  x,
  period = c("year", "quarter", "month", "day", "identity"),
  rolling_window = 1,
  complete = TRUE,
  plot = c(FALSE, TRUE, "silent"),
  plot_ridgelines = TRUE,
  as.xts = TRUE,
  ...
) {
  ## CMD check
  .date <- value <- variable <- prob <- NULL

  period <- match.arg(period)
  plot <- as.character(plot)
  plot <- match.arg(plot)
  plot <- as.logical(plot)

  if (period != "identity" && !isFALSE(plot) && missing(plot_ridgelines)) {
    plot_ridgelines <- !length(missingSuggets("ggridges"))
  }
  check_series_packages(
    "proportion_topics", period, rolling_window, as.xts, plot, plot_ridgelines
  )

  if (complete) {
    proportions <- switch(
      class(x)[1],
      LDA = {
        dcast(melt(x), .id ~ topic, value.var = "prob")
      },
      rJST = {
        dcast(melt(x), .id ~ topic + sent, value.var = "prob")
      },
      JST = {
        dcast(melt(x), .id ~ sent + topic, value.var = "prob")
      },
      stop("Undefined input")
    )
  } else {
    proportions <- switch(
      class(x)[1],
      LDA = {
        dcast(melt(x), .id ~ topic, value.var = "prob")
      },
      rJST = {
        # dcast(melt(x), .id ~ topic, value.var = "prob", fun.aggregate = sum)
        dcast(
          melt(x)[, list(prob = sum(prob)), by = c("topic", ".id")],
          .id ~ topic,
          value.var = "prob"
        )
      },
      JST = {
        # dcast(melt(x), .id ~ sent, value.var = "prob", fun.aggregate = sum)
        dcast(
          melt(x)[, list(prob = sum(prob)), by = c("sent", ".id")],
          .id ~ sent,
          value.var = "prob"
        )
      },
      stop("Undefined input")
    )
  }

  proportions <- merge(
    sentopics_date(x),
    proportions,
    by = ".id",
    sort = FALSE
  )

  ## early return
  if (period == "identity") {
    data.table::setnames(proportions, ".date", "date")
    return(proportions)
  }

  proportions <- proportions[,
    c(lapply(.SD, mean)),
    .SDcols = -c(".id", ".date"),
    by = list(date = floor_date(`.date`, period))
  ]
  proportions <- proportions[order(date)]

  ## quick check
  if (
    !isTRUE(all.equal(
      rowSums(proportions[, -c("date")]),
      rep(1, nrow(proportions))
    ))
  ) {
    stop(
      "Computation of topic proportions failed. Please contact the author of the package to report the issue."
    )
  }

  if (rolling_window > 1) {
    ## Store existing dates
    idx <- proportions$date
    ## Fill empty periods
    proportions <- merge(
      data.table(
        date = seq(min(proportions$date), max(proportions$date), by = period)
      ),
      proportions,
      by = "date",
      all.x = TRUE
    )

    ## Set default parameter for rolling
    dots <- list(...)
    if (is.null(dots$FUN)) {
      dots$FUN <- mean
    }
    if (is.null(dots$na.rm)) {
      dots$na.rm <- TRUE
    }
    if (is.null(dots$fill)) {
      dots$fill <- NA
    }
    if (is.null(dots$align)) {
      dots$align <- "right"
    }

    cols <- setdiff(names(proportions), c("date"))
    proportions[,
      (cols) := lapply(.SD, function(col) {
        do.call(
          zoo::rollapply,
          c(
            list(data = col, width = rolling_window),
            dots
          )
        )
      }),
      .SDcols = cols
    ]

    proportions <- proportions[date %in% idx]
  }

  ## Prepare plot
  if (!isFALSE(plot)) {
    plot_data <- proportions[, lapply(.SD, nafill, type = "locf")]
    plot_data <- stats::na.omit(melt(plot_data, id.vars = "date"))

    if (inherits(x, "LDA") | !complete) {
      colorScope <- "L1"
    } else {
      colorScope <- c("L1", "L2")
    }

    # if (plot_ridgelines & length(missingSuggets("ggridges")) == 0) {
    if (plot_ridgelines) {
      plot_data <- plot_data[, list(
        date,
        value = value / max(abs(`value`)),
        `variable`
      )]

      p_proportions <-
        ggplot2::ggplot(
          plot_data,
          ggplot2::aes(
            date,
            height = value,
            y = variable,
            group = variable,
            fill = variable
          )
        ) +
        ggridges::geom_ridgeline(min_height = 0, scale = 1 / 1.1) +
        # ggplot2::scale_x_date(expand = c(0,0)) +
        ggplot2::scale_fill_manual(values = make_colors(x, colorScope)) +
        ggplot2::guides(fill = "none") +
        ggplot2::ylab(ifelse(
          inherits(x, "JST"),
          "Sentiment proportion",
          "Topical proportion"
        )) +
        ggplot2::xlab("Date")
    } else {
      # if (plot_ridgelines) message("Package `ggridges` is missing. Defaulting to standard ggplot.")

      # plot_data[, cum_value := cumsum(value), by = "date"]
      p_proportions <-
        ggplot2::ggplot(plot_data, ggplot2::aes(date, value, fill = variable)) +
        ggplot2::geom_area(position = ggplot2::position_stack(reverse = TRUE)) +
        # ggplot2::guides(fill = ggplot2::guide_legend(reverse = TRUE,
        #                                              title = ifelse(inherits(x, "JST"), "Sentiment", "Topic"))) +
        ggplot2::guides(fill = "none") +
        ggplot2::scale_fill_manual(values = make_colors(x, colorScope)) +
        ggplot2::scale_y_continuous(
          expand = c(0, 0),
          labels = function(breaks) sprintf("%.f%%", breaks * 100),
          limits = c(0, NA)
        ) +
        ggplot2::scale_x_date(expand = c(0, 0)) +
        ggplot2::ylab(ifelse(
          inherits(x, "JST"),
          "Sentiment proportion",
          "Topical proportion"
        )) +
        ggplot2::xlab("Date") +
        ggplot2::facet_wrap(. ~ variable)

      # for non-LDA models, draw line only at intersection between upper layer
      # labels
      ## With the update and the built-in facet wrap, the distinction no longer
      ## make sense
      # if (inherits(x, "LDA") | !complete) {
      p_proportions <- p_proportions +
        ggplot2::geom_line(position = ggplot2::position_stack(reverse = TRUE))
      # } else {
      #   tmp <- create_labels(x, flat = FALSE)
      #   tmp <- sapply(tmp$L1, paste0, "_", tmp$L2[length(tmp$L2)], USE.NAMES = FALSE)
      #   plot_data_alt <- plot_data[, list(variable, value = cumsum(value)), by = "date"]
      #   plot_data_alt <- plot_data_alt[variable %in% tmp]
      #   p_proportions <- p_proportions +
      #     ggplot2::geom_line(data = plot_data_alt)
      # }
    }

    if (isTRUE(plot)) print(p_proportions)
  }

  if (as.xts) {
    proportions <- xts::as.xts(proportions, dateFormat = "Date")
  }

  if (!isFALSE(plot)) {
    attr(proportions, "plot") <- p_proportions
  }

  proportions
}
#' @rdname proportion_topics
#' @export
plot_proportion_topics <- function(
  x,
  period = c("year", "quarter", "month", "day"),
  rolling_window = 1,
  complete = TRUE,
  plot_ridgelines = TRUE,
  ...
) {
  period <- match.arg(period)
  if (missing(plot_ridgelines)) {
    plot_ridgelines <- !length(missingSuggets("ggridges"))
  }
  res <- proportion_topics(
    x,
    period,
    rolling_window,
    complete,
    plot_ridgelines,
    plot = "silent",
    as.xts = FALSE,
    ...
  )
  attr(res, "plot")
}

#' @keywords internal
days_period <- function(date, period) {
  if (period == "day") {
    return(rep(1, length(date)))
  }
  attributes(date)
  tmp <- data.table::transpose(
    lapply(date, function(x) rev(seq(x, by = period, length.out = 2)))
  )
  for (i in seq_along(tmp)) {
    class(tmp[[i]]) <- "Date"
  }
  as.numeric(difftime(tmp[[1]], tmp[[2]]))
}

#' @keywords internal
make_colors <- function(x, dimrange = c("L1", "L2")) {
  params <- sentopicsmodel_params(x)
  if (!("L2" %in% dimrange)) {
    params$L2 <- 1L
  }
  if (params$L1 < 10) {
    cols <- unlist(lapply(
      RColorBrewer::brewer.pal(max(params$L1, 3), "Set1"),
      spreadColor,
      params$L2,
      range = .2
    ))
  } else {
    cols <- unlist(lapply(
      grDevices::colorRampPalette(RColorBrewer::brewer.pal(7, "Set1"))(
        params$L1
      ),
      spreadColor,
      params$L2,
      range = .2
    ))
  }
  cols
}

#' @keywords internal
sentopicsmodel_params <- function(x) {
  x <- as.sentopicsmodel(x)
  c(
    x[c(
      "L1",
      "L2",
      # "L1prior", "L2prior", "beta",
      "L1cycle",
      "L2cycle"
    )],
    attributes(x)[c("reverse", "Sdim")],
    L1_name = ifelse(attr(x, "reverse") == TRUE, "topic", "sentiment"),
    L2_name = ifelse(attr(x, "reverse") == FALSE, "topic", "sentiment")
  )
}
