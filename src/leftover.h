#ifndef RANDOMIZR_LEFTOVER_H
#define RANDOMIZR_LEFTOVER_H
#include <vector>

bool leftover_is_unequal(const std::vector<double>& r, int left);
std::vector<double> leftover_weights(std::vector<double> r, int left);
std::vector<int> draw_leftover(const std::vector<double>& r, int left);

#endif
