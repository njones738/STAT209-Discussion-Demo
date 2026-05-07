#include <Rcpp.h>
#include <R.h>            // for unif_rand / GetRNGstate / PutRNGstate
using namespace Rcpp;

// Generate `n` company IDs, each a string of `digits` characters drawn
// uniformly from '0'..'9'. RNG state is taken from R via GetRNGstate(),
// so set.seed() in R determines the output.
//
// [[Rcpp::export(.make_company_ids_cpp)]]
CharacterVector make_company_ids_cpp(int n, int digits = 16) {
  if (n < 0) stop("`n` must be >= 0.");
  if (digits <= 0) stop("`digits` must be >= 1.");

  CharacterVector out(n);
  GetRNGstate();
  std::string buf;
  buf.resize(digits);
  for (int i = 0; i < n; ++i) {
    for (int d = 0; d < digits; ++d) {
      // unif_rand() returns [0, 1); multiply by 10 and floor to get a digit
      int k = static_cast<int>(unif_rand() * 10.0);
      if (k > 9) k = 9;          // edge guard against unif_rand() == nextafter(1.0, ...)
      if (k < 0) k = 0;
      buf[d] = '0' + k;
    }
    out[i] = buf;
  }
  PutRNGstate();
  return out;
}
