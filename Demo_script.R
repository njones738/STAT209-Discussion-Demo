# ======================================================================================================================================= # nolint
# Package Creation
# ======================================================================================================================================= # nolint
library(devtools)
library(usethis)

fold_pth <- "n:/Classes/PhD/2026_2SRING/STAT209/Discussion/"
package_name <- "somePackageName"
package_pth <- file.path(fold_pth, package_name)

usethis::create_package(package_pth)
usethis::use_r("some_function")

# #' Print Hello World with a repeated symbol
# #'
# #' @param s A string value :: Controls the symbol printed after "Hello World". Default value is "!".                               # nolint
# #' @param d An integer value :: Controls the number of times the symbol 's' is repeated. Default value is 1.                         # nolint
# #' 
# #' @return Prints the string "Hello World " followed by 'd' repetitions of the symbol 's'.                                            # nolint
# #'
# #' @example
# #' some_function()
# #' some_function(s = "!", d = 10)
# #' some_function(s = "!?", d = 5)
# #'
# #' @export
# some_function <- function(s = "!", d = 1) { print(paste0("Hello World ", paste(rep(s, d), collapse = ""))) }                         # nolint

devtools::document(package_pth)
devtools::load_all(package_pth)

?some_function

test_1 <- some_function()
test_2 <- some_function(s = "!", d = 10)
test_3 <- some_function(s = "!?", d = 5)

cat(paste0("(s, d) = ('!',  1) :: ", test_1, "\n",
           "(s, d) = ('!', 10) :: ", test_2, "\n",
           "(s, d) = ('!?', 5) :: ", test_3, "\n"))



# ======================================================================================================================================= # nolint
# 'Test Other Functions'
# ======================================================================================================================================= # nolint
library(devtools)

fold_pth <- "N:/Classes/PhD/2026_2SRING/STAT209/Discussion"
package_name <- "somePackageName"
package_pth <- file.path(fold_pth, package_name)

devtools::document(package_pth)
devtools::load_all(package_pth)

set.seed(59910214)

n_industries   <- 5
industry_means <- rnorm(n_industries, mean = 0, sd = 1)
industry_cov   <- rnorm(n_industries ** 2, mean = 0, sd = 1)

companies <- simulate_companies(
  n_companies = 500,
  n_industries = n_industries,
  industry_means = industry_means,
  industry_cov = industry_cov,
  n = 5000,                               # average company headcount
  d = 8,                                  # average number of departments
  r = 1000000,                            # average revenue
  opc = 700000,                           # average operating costs
  rw_prop = 0.35,                         # average proportion of remote work
  avg_sal = 85000,                        # average salary
  cr = 0.18,                              # average churn rate
  use_rcpp = FALSE,
  seed = 59910214
)

create_dashboard(companies)

# ======================================================================================================================================= # nolint
# Initial Rcpp Example
# ======================================================================================================================================= # nolint
library(Rcpp)

?cppFunction

cppFunction(code = {"int fibonacci(const int x) { if (x < 2) return(x); return (fibonacci(x - 1)) + fibonacci(x - 2); }"})            # nolint

usethis::use_rcpp("fibonacci")

# #include "Rcpp.h"

# // [[Rcpp::export]]
# int fibonacci(const int x) {
#    if (x < 2) return(x);
#    return (fibonacci(x - 1)) + fibonacci(x - 2);
# }

sourceCpp("src/fibonacci.cpp")

fibonacci(x = 1)
fibonacci(x = 2)
fibonacci(x = 3)
fibonacci(x = 30)

# ======================================================================================================================================= # nolint
# Modified Pure R
# ======================================================================================================================================= # nolint

usethis::use_r("some_function")

# #' Print Hello World with a repeated symbol n times
# #'
# #' @param n A interger value :: Controls the number of prints. Required.                                                                                               # nolint
# #' @param s A string value :: Controls the symbol printed after "Hello World". Default value is "!".                                                                   # nolint
# #' @param d An integer value :: Controls the number of times the symbol 's' is repeated. Default value is 1.                                                           # nolint
# #' 
# #' @return n prints of the string "Hello World " followed by 'd' repetitions of the symbol 's'.                                                                        # nolint
# #'
# #' @example
# #' some_function_n(n = 1)
# #' some_function_n(n = 1, s = "!", d = 10)
# #' some_function_n(n = 100, s = "!?", d = 5)
# #'
# #' @export
# some_function_n <- function(n, s = "!", d = 1) { for (i in 1:n) { some_function(n = n, s = s, d = d) } }                                                               # nolint


# ======================================================================================================================================= # nolint
# Modified w/ Rcpp
# ======================================================================================================================================= # nolint
library(Rcpp)

usethis::use_rcpp("some_function_rcpp")

# #include <Rcpp.h>      // (1)                                           # nolint
# using namespace Rcpp;  // (2)                                           # nolint
#
# //' Print Hello World with a repeated symbol
# //'
# //' @param s A string value. Controls the symbol printed after "Hello World".
# //' @param d An integer value. Controls the number of times the symbol `s` is repeated.                                     # nolint
# //'
# //' @return Prints the string "Hello World " followed by `d` repetitions of `s`.                                        # nolint
# //'
# //' @examples
# //' some_function_cpp()
# //' some_function_cpp(s = "!", d = 10)
# //' some_function_cpp(s = "!?", d = 5)
# //'
# //' @export
# // [[Rcpp::export]]
# void some_function_cpp(std::string s = "!", int d = 1) {
#   std::string repeated_symbol = "";                                                                                         # nolint
#   for (int i = 0; i < d; i++) { repeated_symbol += s; }                                                                     # nolint
#   Rcpp::Rcout << "Hello World " << repeated_symbol << std::endl;                                                            # nolint
# }
#
# //' Print Hello World with a repeated symbol n times
# //'
# //' @param n An integer value. Controls the number of prints.
# //' @param s A string value. Controls the symbol printed after "Hello World".
# //' @param d An integer value. Controls the number of times the symbol `s` is repeated.
# //'
# //' @return Prints `n` lines of the string "Hello World " followed by `d` repetitions of `s`.
# //'
# //' @examples
# //' some_function_n_cpp(n = 1)
# //' some_function_n_cpp(n = 1, s = "!", d = 10)
# //' some_function_n_cpp(n = 100, s = "!?", d = 5)
# //'
# //' @export
# // [[Rcpp::export]]
# void some_function_n_cpp(int n, std::string s = "!", int d = 1) { for (int i = 0; i < n; i++) { some_function_cpp(s, d); } }

usethis::use_r("some_function")

# #' Print Hello World with a repeated symbol n times
# #'
# #' @param n A interger value :: Controls the number of prints. Required.                                                                                               # nolint
# #' @param s A string value :: Controls the symbol printed after "Hello World". Default value is "!".                                                                   # nolint
# #' @param d An integer value :: Controls the number of times the symbol 's' is repeated. Default value is 1.                                                           # nolint
# #' @param use_rcpp A boolean value :: Indicates whether to use pure R or Rcpp. Default value is FALSE.                                                                 # nolint
# #' 
# #' @return n prints of the string "Hello World " followed by 'd' repetitions of the symbol 's'.                                                                        # nolint
# #'
# #' @example
# #' some_function_n(n = 1)
# #' some_function_n(n = 1, s = "!", d = 10, use_rcpp = TRUE)
# #' some_function_n(n = 100, s = "!?", d = 5)
# #'
# #' @export
# some_function_n <- function(n, s = "!", d = 1, use_rcpp = FALSE) {                                                              # nolint
#   ifelse(use_rcpp,                                                                                                              # nolint
#          some_function_n_cpp(n = n, s = s, d = d),                                                                              # nolint
#          for (i in 1:n) { some_function(n = n, s = s, d = d) })                                                                 # nolint
# }                                                                                                                               # nolint

Rcpp::compileAttributes(package_pth)
devtools::document(package_pth)
devtools::load_all(package_pth)

# ======================================================================================================================================= # nolint
# Benchmark Code
# ======================================================================================================================================= # nolint

library(devtools)

fold_pth <- "N:/Classes/PhD/2026_2SRING/STAT209/Discussion"
package_name <- "somePackageName"
package_pth <- file.path(fold_pth, package_name)

devtools::document(package_pth)
devtools::load_all(package_pth)

bm_sz <- seq(5000, 500000, 5000)
bm_iter <- c(30)

run_benchmark(sizes = bm_sz, 
              iter = bm_iter
             )


# bm_df <- read_csv("")

# unique(bm_df$mode)

# ======================================================================================================================================= # nolint
# Steps 4 & 5
# ======================================================================================================================================= # nolint

library(devtools)

fold_pth <- "N:/Classes/PhD/2026_2SRING/STAT209/Discussion"
package_name <- "somePackageName"
package_pth <- file.path(fold_pth, package_name)

devtools::document(package_pth)
devtools::load_all(package_pth)
devtools::check(package_pth)
devtools::build(package_pth)