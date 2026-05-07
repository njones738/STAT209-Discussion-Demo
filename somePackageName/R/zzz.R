## Internal: Rcpp / R-fallback dispatch
##
## The percentile_rank, bulk_percentile_rank, and make_company_ids wrappers
## use a compiled C++ implementation when the package was built with a
## C++ toolchain, and a pure-R reference implementation when it wasn't.
##
## The decision is cached at .onLoad() in a package-internal option so we
## don't pay the lookup cost on every call.
##
## To force one path or the other for testing:
##   options(somePackageName.cpp_available = TRUE)   # require compiled
##   options(somePackageName.cpp_available = FALSE)  # force R fallback

.cpp_available <- function() {
  v <- getOption("somePackageName.cpp_available", default = NULL)
  if (!is.null(v)) return(isTRUE(v))
  ok <- .detect_cpp()
  options(somePackageName.cpp_available = ok)
  ok
}

.detect_cpp <- function() {
  # Two-stage check, in increasing strictness:
  #   1. is the routine registered with the dynamic loader at all?
  #   2. can we actually .Call it without error?
  # Stage 1 is cheaper and usually sufficient; stage 2 catches the
  # rare case where a stale registration survives a partial unload.
  loaded <- tryCatch(
    is.loaded("_somePackageName_percentile_rank_cpp",
              PACKAGE = "somePackageName", type = "Call"),
    error = function(e) FALSE
  )
  if (!isTRUE(loaded)) return(FALSE)
  tryCatch({
    .percentile_rank_cpp(numeric(0), numeric(0))
    TRUE
  }, error = function(e) FALSE)
}

.onLoad <- function(libname, pkgname) {
  options(somePackageName.cpp_available = .detect_cpp())
}

# ---------------------------------------------------------------------------
# Internal helper: scope-set the somePackageName.cpp_available option
#
# Used by simulate_companies() and create_dashboard()'s `use_rcpp` argument
# to apply the requested mode for the duration of one call (or one Shiny
# session) and then restore whatever was in effect before.
#
# Returns a zero-argument function that, when called, restores the option
# to its previous value. Pair with on.exit() (for short-lived calls) or
# session$onSessionEnded() (for live Shiny sessions).
#
# If `use_rcpp = TRUE` is requested but the compiled symbols are not loaded,
# emits a warning and silently degrades to the R fallback so the call
# still works.
# ---------------------------------------------------------------------------

.set_use_rcpp <- function(use_rcpp) {
  use_rcpp <- isTRUE(use_rcpp)
  if (use_rcpp && !.detect_cpp()) {
    warning(
      "use_rcpp = TRUE but the compiled helpers are not loaded. ",
      "Falling back to the R reference. To enable the compiled fast path, ",
      "build the package with Rcpp::compileAttributes() then ",
      "devtools::install().",
      call. = FALSE
    )
    use_rcpp <- FALSE
  }
  old <- getOption("somePackageName.cpp_available", default = NULL)
  options(somePackageName.cpp_available = use_rcpp)
  function() options(somePackageName.cpp_available = old)
}

.onAttach <- function(libname, pkgname) {
  if (!isTRUE(getOption("somePackageName.cpp_available", FALSE))) {
    packageStartupMessage(
      "somePackageName: Rcpp helpers not compiled - using R fallbacks ",
      "(slower at large n). To enable the compiled fast path, run:\n",
      "  install.packages('Rcpp')\n",
      "  Rcpp::compileAttributes('somePackageName')\n",
      "  devtools::install('somePackageName')   # or R CMD INSTALL ."
    )
  }
}
