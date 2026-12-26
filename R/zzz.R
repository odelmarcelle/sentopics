.onLoad <- function(
  libname = find.package("sentopics"),
  pkgname = "sentopics"
) {
  # CRAN note avoidance
  if (getRversion() >= "2.15.1") {
    utils::globalVariables(c(
      # ".", ".N", ".SD", ":=", "V1", "V2", "V3", "i", "i.prob", "value.y",
      # "id", "lexicon", "model", "parent", "prob", "sentiment",
      # "topic", "value", "vocab", "word", "x", "texts", "label",
      # "LoughranMcDonald"
    ))
  }
  # Older versions of future do not export reset().
  register_reset <- function(...) {
    if ("reset" %in% getNamespaceExports("future")) {
      registerS3method(
        "reset", "sentopicsmodel", reset.sentopicsmodel,
        envir = asNamespace("future")
      )
    }
  }
  setHook(packageEvent("future", "onLoad"), register_reset)
  if (isNamespaceLoaded("future")) register_reset()
  invisible()
}

.onUnload <- function(libpath) {
  library.dynam.unload("sentopics", libpath)
}

Rcpp::loadModule("model_module", TRUE)
