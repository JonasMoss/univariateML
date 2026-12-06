// Evaluate the exact occupancy sum with an explicit total-count truncation.
#include <algorithm>
#include <cmath>
#include <iomanip>
#include <iostream>
#include <vector>

int main() {
    constexpr int n = 25;
    const std::vector<double> means{0.5, 2, 10};
    const std::vector<int> limits{55, 120, 390};
    std::cout << "truth,n,max_total,escape_probability,omitted_mass_bound\n";
    std::cout << std::setprecision(12);
    for (std::size_t i = 0; i < means.size(); ++i) {
        const double mu = means[i];
        const int max_total = limits[i];
        // Q is half the sum of X_i(X_i-1).
        const int max_q = max_total * max_total / (2 * n);
        const int stride = max_q + 1;
        std::vector<long double> current((max_total + 1) * stride, 0);
        auto next = current;
        std::vector<long double> mass(max_total + 1);
        mass[0] = std::exp(-static_cast<long double>(mu));
        for (int k = 1; k <= max_total; ++k) {
            mass[k] = mass[k - 1] * mu / k;
        }
        current[0] = 1;
        for (int j = 0; j < n; ++j) {
            std::fill(next.begin(), next.end(), 0);
            for (int s = 0; s <= max_total; ++s) {
                for (int q = 0; q <= max_q; ++q) {
                    const long double p = current[s * stride + q];
                    if (p == 0) continue;
                    for (int k = 0; s + k <= max_total; ++k) {
                        const int q_new = q + k * (k - 1) / 2;
                        if (q_new > max_q) break;
                        next[(s + k) * stride + q_new] += p * mass[k];
                    }
                }
            }
            current.swap(next);
        }
        long double escape = 0;
        for (int s = 1; s <= max_total; ++s) {
            for (int q = 0; 2 * n * q <= s * s; ++q) {
                escape += current[s * stride + q];
            }
        }
        const double threshold = max_total + 1;
        const double mean_total = n * mu;
        const double omitted = std::exp(-mean_total + threshold *
            (1 + std::log(mean_total / threshold)));
        std::cout << mu << ',' << n << ',' << max_total << ',' << escape << ',' << omitted << '\n';
    }
}
