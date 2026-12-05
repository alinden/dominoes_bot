#pragma once

#include <algorithm>
#include <array>

namespace dominoes {

// Reuse the 150-point evaluator. Preserve both distances once both scores
// can be shifted down by the target difference. Earlier, place the trailing
// score at zero and scale the remaining distance to the 150-point range.
inline std::array<double, 2> project_scores_to_150(int own, int other, int target) {
    const int offset = std::min({own, other, target - 150});
    const double scale = 150.0 / (target - offset);
    return {(own - offset) * scale, (other - offset) * scale};
}

}  // namespace dominoes
