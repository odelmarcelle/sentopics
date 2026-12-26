
<!-- README.md is generated from README.Rmd. Please edit that file -->

# sentopics

<!-- badges: start -->

[![CRAN
Version](https://www.r-pkg.org/badges/version/sentopics)](https://CRAN.R-project.org/package=sentopics)
[![Codecov test
coverage](https://codecov.io/gh/odelmarcelle/sentopics/branch/master/graph/badge.svg?token=V6M82L4ZCX)](https://app.codecov.io/gh/odelmarcelle/sentopics)
[![R-CMD-check](https://github.com/odelmarcelle/sentopics/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/odelmarcelle/sentopics/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

## Installation

A stable version `sentopics` is available on CRAN:

``` r
install.packages("sentopics")
```

The latest development version can be installed from GitHub:

``` r
devtools::install_github("odelmarcelle/sentopics") 
```

Installing the development version from source requires the platform's R
package build tools and a compatible C++ compiler.

## Basic usage

Using a sample of press conferences from the European Central Bank, an
LDA model is easily created from a list of tokenized texts. See
<https://quanteda.io> for details on `tokens` input objects and
pre-processing functions.

``` r
library("sentopics")
print(ECB_press_conferences_tokens, 2)
# Tokens consisting of 4,568 documents and 4 docvars.
# 1_1 :
#  [1] "outcome"           "meeting"           "decision"
#  [4] ""                  "ecb"               "general"
#  [7] "council"           "governing_council" "executive"
# [10] "board"             "accordance"        "escb"
# [ ... and 8 more ]
#
# 1_2 :
#  [1] ""           "state"      "government" "member"     "executive"
#  [6] "board"      "ecb"        "president"  "vice"       ""
# [11] "president"  "date"
# [ ... and 14 more ]
#
# [ reached max_ndoc ... 4,566 more documents ]
set.seed(123)
lda <- LDA(ECB_press_conferences_tokens, K = 3, alpha = .1)
lda <- fit(lda, 100)
lda
# An LDA model with 3 topics. Currently fitted by 100 Gibbs sampling iterations.
# ------------------Useful methods------------------
# fit       :Estimate the model using Gibbs sampling
# summary   :Summarize the model, corpus and leading words
# coef      :Extract fitted probability distributions
# logLik    :Extract the collapsed joint log-likelihood
# melt      :Extract estimated document-topic/sentiment mixtures
# top_words :Return a data.table with the top words of each topic/sentiment
# plot      :Plot a sunburst chart representing the estimated mixtures
# This message is displayed once per session, unless calling `print(x, extended = TRUE)`
```

Use `coef()` to extract the estimated distributions. For LDA, `theta`
gives the topic probabilities for each document and `phi` gives the word
probabilities for each topic.

``` r
# The document-topic distributions
head(coef(lda)$theta)
#       topic
# doc_id      topic1      topic2    topic3
#    1_1 0.121387283 0.005780347 0.8728324
#    1_2 0.004291845 0.175965665 0.8197425
#    1_3 0.150684932 0.013698630 0.8356164
#    1_4 0.009708738 0.009708738 0.9805825
#    1_5 0.008849558 0.008849558 0.9823009
#    1_6 0.006993007 0.006993007 0.9860140
# The document-topic in a 'long' format & optionally with meta-data
head(melt(lda, include_docvars = FALSE))
#     topic    .id        prob
#    <fctr> <char>       <num>
# 1: topic1    1_1 0.121387283
# 2: topic1    1_2 0.004291845
# 3: topic1    1_3 0.150684932
# 4: topic1    1_4 0.009708738
# 5: topic1    1_5 0.008849558
# 6: topic1    1_6 0.006993007
# The most probable words per topic
top_words(lda, output = "matrix") 
#       topic1            topic2      topic3
#  [1,] "price"           "euro_area" "inflation"
#  [2,] "growth"          "growth"    "cent"
#  [3,] "inflation"       "economic"  "governing_council"
#  [4,] "monetary"        "fiscal"    "projection"
#  [5,] "rate"            "market"    "ecb"
#  [6,] "development"     "economy"   "meeting"
#  [7,] "euro_area"       "quarter"   "staff"
#  [8,] "annual"          "policy"    "per"
#  [9,] "economic"        "country"   "president"
# [10,] "price_stability" "reform"    "press"
```

Two visualization are also implemented: `plot_top_words()` display the
most probable words and `plot()` summarize the topic proportions and
their top words.

``` r
plot(lda)
```

<img src="man/figures/README-plot-lda-1.png" style="display: block; margin: auto;" />

The ECB tokens include dates but no sentiment scores. Use the
Picault–Renault lexicon to score each paragraph for economic conditions
(`EC`), then match the scores to the fitted model by document ID. The
scores are normalized by press conference, so individual paragraph
scores can fall outside the range −1 to 1.

``` r
scores <- compute_PicaultRenault_scores(ECB_press_conferences)
sentopics_sentiment(lda) <- scores[names(tokens(lda)), "EC"]

head(sentopics_date(lda), 2)
#       .id      .date
#    <char>     <Date>
# 1:    1_1 1998-06-09
# 2:    1_2 1998-06-09
head(sentopics_sentiment(lda), 2)
#       .id .sentiment
#    <char>      <num>
# 1:    1_1  -4.137931
# 2:    1_2   0.000000
head(proportion_topics(lda, period = "month"), 2)
#                topic1    topic2    topic3
# 1998-06-01 0.05131741 0.1602709 0.7884116
# 1998-07-01 0.20030897 0.1859532 0.6137378
plot_sentiment_breakdown(lda, period = "quarter", rolling_window = 3)
```

<img src="man/figures/README-series-1.png" width="100%" />

## Advanced usage

See the package vignettes for a more extensive introduction to its
features.

``` r
vignette("Basic_usage", package = "sentopics")
vignette("Topical_time_series", package = "sentopics")
```
