#ifndef RANDOMIZR_LEFTOVER_H
#define RANDOMIZR_LEFTOVER_H
#include <vector>

// A remainder within this of 0 or 1 is whole: the draw, the probabilities, and
// the permutation functions all settle it the same way.
const double LEFTOVER_TOL = 1e-8;

bool leftover_is_unequal(const std::vector<double>& r, int left);
std::vector<double> leftover_weights(std::vector<double> r, int left);
std::vector<int> draw_leftover(const std::vector<double>& r, int left);

#endif
