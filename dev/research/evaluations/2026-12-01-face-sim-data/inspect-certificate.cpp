// Inspect the nomination and root-inclusion stages for one replayed sample.
// Supply the data as decimal binary64 round-trippable values on stdin.
#include "cppunivariate/distributions/lst/certificate.hpp"
#include <iomanip>
#include <iostream>
#include <vector>

int main() {
    std::vector<double> x;
    double value;
    while (std::cin >> value) x.push_back(value);
    cppunivariate::t_cert_detail::Data data;
    if (!cppunivariate::t_cert_detail::data({x.data(), x.size()}, data)) return 1;
    std::cout << std::setprecision(11);
    for (double floor : {1., 2.}) {
        cppunivariate::t_cert_detail::Engine engine(data, floor,
                                                   cppunivariate::certificate_budget(200), 200);
        cppunivariate::t_cert_detail::Profile best;
        best.delta = {-INFINITY, -INFINITY};
        for (int j = 0; j <= 32; ++j) {
            const double nu = j == 0 ? floor : floor * std::exp(std::log(1000 / floor) * j / 32);
            const auto profile = engine.at(nu);
            if (engine.failure) {
                std::cout << "floor " << floor << " profile failure " << engine.failure
                          << " at df " << nu << '\n';
                break;
            }
            if (profile.delta.lo > best.delta.lo) best = profile;
        }
        if (engine.failure) continue;
        std::cout << "floor " << floor << " nominated df " << best.v
                  << " gain lower bound " << best.delta.lo << '\n';
        if (best.v > floor && best.delta.lo > 0) {
            cppunivariate::t_cert_detail::Isolation root;
            const bool included = cppunivariate::t_cert_detail::isolate(engine, best, root);
            std::cout << "isolation succeeded " << included << " stage " << root.stage
                      << " trial df " << root.v0 * root.p[2] << '\n';
        }
    }
}
