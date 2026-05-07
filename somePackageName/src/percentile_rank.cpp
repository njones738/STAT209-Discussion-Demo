#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <vector>
using namespace Rcpp;

// Internal: build an NA-stripped copy of x. O(n), no sort.
// Used by the mean-of-comparisons branch.
static std::vector<double> drop_na(const NumericVector& x) {
  R_xlen_t n = x.size();
  std::vector<double> out;
  out.reserve(n);
  for (R_xlen_t i = 0; i < n; ++i) {
    double xi = x[i];
    if (!NumericVector::is_na(xi)) out.push_back(xi);
  }
  return out;
}

// [[Rcpp::export(.percentile_rank_cpp)]]
NumericVector percentile_rank_cpp(NumericVector x, NumericVector value) {
  R_xlen_t m = value.size();
  NumericVector out(m, NA_REAL);
  if (m == 0) return out;

  // -- Finding B (2026-05-05) -------------------------------------------
  // Strategy switch: at m queries against an n-element population, the
  // sort+binary-search path costs O(n log n + m log n); the
  // mean-of-comparisons path costs O((m + 1) * n). The crossover lies
  // near m == log2(n) (constants notwithstanding). Below that, always
  // sorting was a regression vs. the R reference -- the previous code
  // ran the sort branch unconditionally and lost to `mean(x <= v)` at
  // small m. The dashboard hits this branch with m == 11 every render,
  // and 11 < log2(5000) ~= 12.3 < log2(50000) ~= 15.6 -- so the
  // mean-of-comparisons branch is the right pick at the dashboard's
  // working sizes, while large-m callers still get the sort path.
  std::vector<double> xc = drop_na(x);
  R_xlen_t nc = static_cast<R_xlen_t>(xc.size());
  if (nc == 0) return out;

  double thresh = std::log2(static_cast<double>(nc));
  bool use_sort = (static_cast<double>(m) >= thresh);

  if (!use_sort) {
    // Mean-of-comparisons branch: O(m * nc), no sort, contiguous scan.
    for (R_xlen_t j = 0; j < m; ++j) {
      double v = value[j];
      if (NumericVector::is_na(v)) continue;
      R_xlen_t k = 0;
      for (R_xlen_t i = 0; i < nc; ++i) {
        if (xc[i] <= v) ++k;
      }
      out[j] = static_cast<double>(k) / static_cast<double>(nc);
    }
  } else {
    // Sort + binary-search branch: O(nc log nc) once, then O(log nc) / query.
    std::sort(xc.begin(), xc.end());
    for (R_xlen_t j = 0; j < m; ++j) {
      double v = value[j];
      if (NumericVector::is_na(v)) continue;
      auto it = std::upper_bound(xc.begin(), xc.end(), v);
      R_xlen_t k = static_cast<R_xlen_t>(it - xc.begin());
      out[j] = static_cast<double>(k) / static_cast<double>(nc);
    }
  }
  return out;
}

// [[Rcpp::export(.bulk_percentile_rank_cpp)]]
NumericVector bulk_percentile_rank_cpp(List x_list, NumericVector value) {
  R_xlen_t m = x_list.size();
  if (value.size() != m) {
    stop("`value` must have length equal to length(x_list).");
  }
  NumericVector out(m, NA_REAL);

  // -- Finding A (2026-05-05) -------------------------------------------
  // One query per population, by definition of this function. The
  // previous implementation sorted each population (O(11 * n log n))
  // and answered a single binary-search query against it -- wasted work
  // at one query per pop. The R reference uses `mean(x <= v)` per pop
  // (O(11 * n), no sort, no allocation) and was 3-5x *faster* than the
  // prior C++ at n = 5k - 50k. We now match the R algorithm: a single
  // single-pass scan per population that computes nc and k together.
  for (R_xlen_t j = 0; j < m; ++j) {
    double v = value[j];
    if (NumericVector::is_na(v)) continue;
    NumericVector x = x_list[j];

    R_xlen_t n = x.size();
    R_xlen_t nc = 0, k = 0;
    for (R_xlen_t i = 0; i < n; ++i) {
      double xi = x[i];
      if (NumericVector::is_na(xi)) continue;
      ++nc;
      if (xi <= v) ++k;
    }
    if (nc == 0) continue;
    out[j] = static_cast<double>(k) / static_cast<double>(nc);
  }
  return out;
}
