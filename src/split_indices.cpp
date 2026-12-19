#include <Rcpp.h>
using namespace Rcpp;

//' @title Split indices
//'
//' @description An optimised version of split for the special case of splitting row indices into groups.
//'
//' @md
//' @param group Integer indices
//' @param n Minimum number of groups. If `max(group)` exceeds `n`,
//'   the result expands to include all groups.
//'
//' @return A list of vectors of indices.
//'
//' @references
//' <https://github.com/hadley/plyr/blob/d57f9377eb5d56107ba3136775f2f0f005f33aa3/src/split-numeric.cpp#L20>
//'
//' @export
//' @examples
//' split_indices(sample(10, 100, rep = TRUE))
//' split_indices(sample(10, 100, rep = TRUE), 10)
// [[Rcpp::export]]
std::vector<std::vector<int>> split_indices(IntegerVector group, int n = 0) {
  if (n < 0)
    stop("n must be a positive integer");

  std::vector<std::vector<int>> ids(n);

  int nx = group.size();
  for (int i = 0; i < nx; ++i) {
    // group is 1-indexed
    if (group[i] > (int)ids.size()) {
      ids.resize(group[i]);
    }

    ids[group[i] - 1].push_back(i + 1);
  }

  return ids;
}
