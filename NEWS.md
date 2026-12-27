# sentopics 1.2.0 (unreleased)

### Breaking changes

* `chains_scores()` now returns a `data.table` with a `chain` column and
  four numeric score columns. For code that used the previous matrix,
  replace `rownames(scores)` with `scores$chain` and
  `unlist(scores[, method])` with `scores[[method]]`.

* Rename the document dimension from `doc_id` to `.id` in `theta` (LDA, JST
  and rJST) and `pi` (JST and rJST). Use `dimnames(coef(model)$theta)$.id`
  to retrieve the document names. Models saved with 1.1.0 retain `doc_id`
  until rebuilt or fitted again. In 1.2.0, `names(tokens(model))` works
  for both saved and newly fitted models.

* **sentopics** no longer exports `reset()` to avoid a name conflict with
  **future**. Use `refit(model, iterations = 0)` to reinitialize a model or
  `refit(model, iterations = n)` to restart estimation for `n` iterations.
  For compatibility, `future::reset(model)` reinitializes the model and
  issues a deprecation warning.

### Other changes

* Improved conversion utilities

* Report unfitted models before plotting, scoring or comparing chains.

* Reject missing or invalid document dates. `sentiment_series()` now reports
  an error if the scaling period has fewer than two observations or no
  variation in sentiment. Use `scale = FALSE` to return the unscaled series.

* Speed up `C_NPMI` coherence by ranking words once per call.

* Compute `C_V` coherence using only the top words of each topic as context
  dimensions. This can change topic and chain rankings.

* Lowercase text before stemming in `compute_PicaultRenault_scores()` so
  capitalization no longer changes dictionary matches. With `return_dfm = TRUE`,
  both dfms now retain parent document and segment IDs.

* `sentopics_sentiment(x) <- value` now requires one finite number per
  document or `NULL` to remove sentiment.

* Prevent a crash when fitting an empty or padding-only corpus. Individual
  empty documents remain supported if the corpus contains a retained word.

* Add `token_assignments()` to extract the topic assigned to each retained
  token. For JST and rJST, it also reports the assigned sentiment and the
  sentiment category matched in the lexicon.

* Add a `tokens()` method for topic models to extract the tokens stored
  after preprocessing or import, together with their document variables.

* Fix `docvars()` for topic models so that it returns only the requested
  document variable when `field` is supplied.

* Add a `plot()` method for `top_words` objects. It displays the selected
  words and scores by topic and sentiment without recomputing the rankings.

* Add `summary()` methods for models and multiple chains.
  Model summaries show corpus and model dimensions, priors and, after fitting,
  the collapsed joint log-likelihood and leading words. Chain summaries show
  the iteration count and log-likelihood for each chain.

* Add `coef()` to extract fitted probabilities with their original dimension
  order and labels. LDA returns `theta` and `phi`. JST and rJST also return
  `pi`.

* Add `logLik()` for LDA, JST and rJST models. It returns the collapsed joint
  log-likelihood of the words and their current assignments, even when
  `computeLikelihood = FALSE`. Merging topics or converting LDA to rJST
  now marks earlier likelihoods as `NA` and preserves iteration numbers.

* Skip some slow tests on CRAN.

* Pass the sunburst chart rotation to Plotly as a numeric value.

# sentopics 1.1.0

* Restrict `ECB_press_conferences` and `ECB_press_conferences_tokens` to
  monetary policy statements and related policy briefings. The packaged
  sample now contains 290 communications and 4,942 original paragraphs,
  from June 1998 through 29 October 2026. Exclude unrelated institutional
  communications, slide-only entries, podcast links and separate decision
  releases accompanying conference statements. Preserve original item and paragraph identifiers,
  including the policy statement sharing the date of the cash-changeover
  event. Record the exclusions and their reasons in the
  [GitHub repository's data-preparation sources](https://github.com/odelmarcelle/sentopics/tree/master/data-raw).
  This changes the data used by existing analyses.

* Fix `get_ECB_press_conferences()` to extract paragraphs with arbitrary HTML
  attributes, including `id`, while continuing to exclude the Q&A transcript.
  Separate host welcome addresses from the President's statement, and remove
  website navigation and transcript correction notices. The parser continues
  to return every indexed HTML item; dataset curation takes place in the
  GitHub repository's `data-raw` sources.

* Extend both ECB corpora through the statement of 29 October 2026, and
  update the parser's default year range to 1998--2026.

* Rebuild both ECB corpora with the updated parser, restoring omitted
  substantive paragraphs in 2021 and correcting speaker sections.
  Apply sample selection before tokenization and frequency-based cleaning.
  Use spaCy 3.8.7 and en_core_web_sm 3.8.0, and record the Python dependencies.

* Skip the expensive Picault-Renault regression tests and stochastic JST/rJST
  convergence tests on CRAN. They continue to run with `devtools::test()`.

* Reduce time-series test fixtures and use deterministic external sentiment
  values in time-series and merging tests, avoiding repeated full-corpus
  Picault-Renault scoring while retaining the dedicated scoring regression.

* Use smaller datasets and shorter source-model fits in conversion tests while
  retaining their posterior, count, integrity and output comparisons.

# sentopics 1.0.2

* Document the topic-oriented preprocessing of `ECB_press_conferences_tokens`,
  the absence of lexicon negators, and the token requirements for valence
  shifters to affect sentiment.

* Explain why `merge_topics()` recomputes rJST sentiment from pooled counts
  and priors, and how to aggregate original sentiment contributions instead.
  Add regression coverage for the pooled posterior calculation.

* Reject `rJST(fitted_lda, lexicon = ...)` when lexicon preprocessing changes
  the fitted tokens or vocabulary, with guidance to initialize a new model.

* Reject unsupported sentiment-layer conversions in `as.LDA()` with a clear
  error and document its structural conversion contract.

* Report missing raw sentiment stored through `docvars()` with an actionable
  error, and clarify that `na.rm` does not permit incomplete document sentiment.

* Validate finite positive active priors and integer iteration, layer and cycle
  counts before sampling, preserving the inactive LDA prior and lexicon zeros.

* Document the intentional in-place caching of raw and scaled sentiment,
  including how time-series functions reuse the stored scaling parameters.

* Isolate each chain's raw and scaled sentiment cache while keeping tokens,
  ordinary document variables and fixed priors in a shared core. Accessing
  chains with `[[`, `$`, or `as.list(copy = FALSE)` assembles temporary views;
  `as.list()` produces independent models. Sentiment caches survive extraction
  and zero-iteration fitting and are invalidated by further sampling.

* Invalidate model-derived raw and scaled sentiment after continued fitting
  or reset, while retaining externally assigned sentiment and the input model.

* Corrected tied FREX ranks in `top_words()` to use empirical CDFs,
  and fixed the documented FREX formula.

* Compute `top_words(method = "term-score")` in log space to avoid
  underflow with many topic and sentiment combinations.

* Use metric-specific default coherence windows in `chains_scores()`
  when `window` is not supplied.

* Clarified that `sentiment_topics(period = "identity")` returns topic-weighted
  sentiment contributions for each document, before aggregation.

* Corrected integer count reconstruction when converting **stm**, **topicmodels**
  (variational LDA), and **keyATM** models. The default `count_method = "heuristic"`
  retains the original fast strategy with corrected residual selection and
  unit-count removal. Set `count_method = "optimized"` to minimize squared error
  in reconstructed source probabilities using a slower, deterministic optimizer.
  Both methods preserve required document, word and topic totals.

* Remove the five documented stop words (`a`, `the`, `an`, `of`, `to`)
  before n-gram matching in `compute_PicaultRenault_scores()`. The original
  full stop list remains unavailable. The new `stopwords` argument accepts
  a custom list; `character(0)` disables removal.

# sentopics 1.0.1

* Fixed double topic weighting in rJST sentiment extraction with
  `method = "proportional"`.

# sentopics 1.0.0

### Breaking changes

* Renamed base class `sentopicmodel` to `sentopicsmodel` for consistency
  with the package name.

* Renamed various functions and classes to snake_case style.
   - renamed function `mergeTopics()` to `merge_topics()`
   - renamed function `topWords()` to `top_words()`
   - renamed function `plot_topWords()` to `plot_top_words()`
   - renamed function `chainsScores()` to `chains_scores()`
   - renamed function `chainsDistances()` to `chains_distances()`
   - renamed S3 class `topWords` to `top_words`
   - renamed S3 class `multiChains` to `multi_chains`

* Corrected naming of Reverse Joint Sentiment/Topic model (rJST).
  To align with this change, internal attributes of `sentopicsmodel` objects
  have been renamed from `reversed` to `reverse`.

* Modified names of columns in the `PicaultRenault_data` dataset to
  syntactically valid names.

* Removed `.sentiment` docvars in `ECB_press_conferences` dataset.

* Fixed a bias in JST and rJST models caused by cached probabilities.

* Fixed a labeling error when extracting sentiment time series for rJST models.

### Other changes

* Reformatted codebase using Air.
* Removed a comprehensive assessment from the `PicaultRenault_data` dataset
  not present in the original paper.
* Fixed model relabelling with stored scaled sentiment, optional arguments in
  `sentiment_series()`, `melt()` dispatch with current **data.table** versions,
  and JST coherence dimension labels.
* Restored R-backed token and assignment indices after sampling errors, and
  record unevaluated log-likelihoods as `NA` when `computeLikelihood = FALSE`.
* LDA inference performance improvements.
* Miscellaneous test improvements.

# sentopics 0.7.7

* Support quanteda 4.5.0.

# sentopics 0.7.6

* Fixed an example following change in suggested dependency.

# sentopics 0.7.5

* Fixed a test following change in suggested dependency.

# sentopics 0.7.4

* Fixed a test

# sentopics 0.7.3

* Renamed `grow()` to `fit()` as a more intuitive name. `grow()` remains in the package for compatibility with older version.
* Aligned the weight argument and the algorithm of `topWords(..., method="FREX")` to the original paper.
* Fixed the unexported function `get_ECB_conferences()` to accommodates changes from the ECB website.
* Fixed the model conversion from newer `seededlda` versions (1.2.0 and subsequent)

# sentopics 0.7.2

* Added `as.LDA()` method for outputs from the **keyATM** package.
* Fixed conflict with `data.table::melt()` when **data.table** was loaded prior to **sentopics**

# sentopics 0.7.1

* Small change of a test sometimes failing on other platforms.

# sentopics 0.7.0

* Improved dependency to older version of R
* Added conversions from other packages (**lda**, **topicmodels** and **stm**)
* Changed the parallel back-end from **doFuture** to **future.apply** (hence removing the `nCores` argument from `grow()`)
* Added a function `LDAvis()` that prepare a dynamic visualization of LDA models using the **LDAvis** package
* Reduced vignettes size
* Bug fix: Fixed an error in `as.tokens.dfm()`

# sentopics 0.6.2

* Bug fix: Corrected an issue with the compilation on newest Linux platforms

# sentopics 0.6.1

* Various documentation updates

# sentopics 0.6.0

* First CRAN release
