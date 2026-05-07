#' Build a "Hello World" string with a repeated symbol
#'
#' Returns the string `"Hello World "` followed by `d` copies of the
#' character `s`. Useful as a smoke test that the package has been
#' installed and loaded correctly.
#'
#' @param s Character scalar. Symbol appended after `"Hello World "`.
#'   Defaults to `"!"`.
#' @param d Integer scalar. Number of times `s` is repeated. Defaults to
#'   `1`.
#'
#' @return A single character string of the form
#'   `"Hello World " + strrep(s, d)`.
#'
#' @examples
#' some_function()
#' some_function(s = "!", d = 3)
#' some_function(s = "*", d = 5)
#'
#' @export
some_function <- function(s = "!", d = 1) { paste0("Hello World ", paste(rep(s, d), collapse = "")) }