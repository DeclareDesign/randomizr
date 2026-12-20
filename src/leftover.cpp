#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <vector>
#include "leftover.h"
using namespace Rcpp;

// Which arms receive the units left over when N * prob_each is not whole.
//
// r holds each arm's fractional part, and `left`, their sum, is the number of
// units left over. An arm's stated probability is met only if the arm receives
// a leftover unit with probability exactly r. Drawing arms in sequence with
// probability proportional to r does that when one unit is left over or when
// the open arms' parts are equal, and misses otherwise: r = (.5, .9, .6) gives
// inclusion of .56, .795, .645. Those cases keep the sequential draw, and with
// it their random number stream. The rest use the maximum entropy design
// (conditional Poisson sampling): a set of arms is drawn with probability
// proportional to the product of its weights, and the weights are solved so
// that each arm's inclusion probability is r.
//
// Chen, Dempster, and Liu (1994), Biometrika 81(3), 457-469.

static const double TOL = LEFTOVER_TOL;

bool leftover_is_unequal(const std::vector<double>& r, int left) {
  if (left < 2) return false;
  double lo = 2.0, hi = -1.0;
  for (double x : r) {
    if (x < TOL) continue;
    lo = std::min(lo, x);
    hi = std::max(hi, x);
  }
  return hi - lo > TOL;
}

// after[i][k]: sum over sets of k arms among i, ..., K - 1 of the product of
// their weights.
static std::vector<std::vector<double>> suffix_sums(const std::vector<double>& w,
                                                    int left) {
  int K = w.size();
  std::vector<std::vector<double>> after(K + 1, std::vector<double>(left + 1, 0.0));
  after[K][0] = 1.0;
  for (int i = K - 1; i >= 0; --i) {
    after[i][0] = 1.0;
    for (int k = 1; k <= left; ++k) {
      after[i][k] = after[i + 1][k] + w[i] * after[i + 1][k - 1];
    }
  }
  return after;
}

// Every r must lie strictly between 0 and 1, and they must sum to `left` up to
// rounding. Each step moves a weight by the square root of the ratio of the
// target odds to the current odds. The full ratio overshoots, and with two arms
// it cycles forever.
std::vector<double> leftover_weights(std::vector<double> r, int left) {
  int K = r.size();
  double total = 0.0;
  for (double x : r) total += x;
  for (double& x : r) x *= left / total;

  std::vector<double> w(K);
  for (int i = 0; i < K; ++i) w[i] = r[i] / (1.0 - r[i]);

  for (int iter = 0; iter < 1000; ++iter) {
    std::vector<std::vector<double>> after = suffix_sums(w, left);
    std::vector<double> before(left + 1, 0.0);
    before[0] = 1.0;
    std::vector<double> next(K);
    double worst = 0.0;
    for (int i = 0; i < K; ++i) {
      double others = 0.0;
      for (int k = 0; k < left; ++k) others += before[k] * after[i + 1][left - 1 - k];
      double p = w[i] * others / after[0][left];
      worst = std::max(worst, std::fabs(p - r[i]));
      next[i] = w[i] * std::sqrt(r[i] / (1.0 - r[i]) * (1.0 - p) / p);
      for (int k = left; k >= 1; --k) before[k] += w[i] * before[k - 1];
    }
    if (!R_finite(worst)) break;
    if (worst < 1e-12) return w;
    w = next;
  }
  stop("Could not find a draw of the leftover units that meets `prob_each`.");
}

// Returns 0-based arms. Arms whose part is 0 or 1 up to rounding are settled
// before the draw.
std::vector<int> draw_leftover(const std::vector<double>& r, int left) {
  std::vector<int> chosen, open;
  std::vector<double> r_open;
  for (int i = 0; i < (int) r.size(); ++i) {
    if (r[i] > 1.0 - TOL) {
      chosen.push_back(i);
    } else if (r[i] >= TOL) {
      open.push_back(i);
      r_open.push_back(r[i]);
    }
  }
  int need = left - (int) chosen.size();
  if (need == 0) return chosen;
  if (need < 0 || need > (int) open.size()) {
    stop("The probabilities must sum to 1.");
  }
  std::vector<double> w = leftover_weights(r_open, need);
  std::vector<std::vector<double>> after = suffix_sums(w, need);
  for (int i = 0; i < (int) open.size() && need > 0; ++i) {
    if (unif_rand() * after[i][need] < w[i] * after[i + 1][need - 1]) {
      chosen.push_back(open[i]);
      --need;
    }
  }
  return chosen;
}

// [[Rcpp::export]]
bool leftover_is_unequal_cpp(std::vector<double> r, int left) {
  return leftover_is_unequal(r, left);
}

// [[Rcpp::export]]
std::vector<double> leftover_weights_cpp(std::vector<double> r, int left) {
  return leftover_weights(r, left);
}

// [[Rcpp::export]]
IntegerVector draw_leftover_cpp(std::vector<double> r, int left) {
  std::vector<int> chosen = draw_leftover(r, left);
  IntegerVector out(chosen.begin(), chosen.end());
  return out + 1;
}
