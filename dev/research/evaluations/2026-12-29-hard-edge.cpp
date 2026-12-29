// Direct Poisson experiments for #87. See the companion note for the bounds.
// One edge for EMG, skew-normal and held-centre Bhattacharjee. Two independent
// displacements at one common width for free-centre Bhattacharjee.
#include <algorithm>
#include <array>
#include <cmath>
#include <cstdint>
#include <cstdlib>
#include <iostream>
#include <random>
#include <vector>

namespace {
constexpr int n = 384;
constexpr double small = 1.5, large = 320, slope = .65, guard = 1e-8;
constexpr int depth = 16;
using Marks = std::array<double,n>;
using Path = std::array<Marks,2>;

struct Plane {
    double moment = 0, cost = 0;
    double upper(double a) const { return moment - a*cost; }
};

struct Node {
    Plane plane;
    double gain = 0, short_gain = 0;
};

// For z >= 0, -log Phi(z) <= 2 phi(z)/z. Sum a geometric majorant
// for the unseen marks on the event U_j >= slope*j for j >= count.
double tail(int count, double a, double b) {
    const double z = slope*count/a - b;
    if (z < 1) return INFINITY;
    return .797884560802866*std::exp(-.5*z*z)/(z*(-std::expm1(-slope*z/a)));
}

struct Template {
    std::vector<double> weight;
    double cost = 0;

    Plane apply(const Path& path, int edges) const {
        double moment = 0;
        for (int e = 0; e < edges; ++e)
            for (std::size_t i = 1; i < weight.size(); ++i)
                moment += path[e][i]*weight[i];
        return {moment, edges*cost};
    }
};

// Propose a location by solving sum lambda(U_i/a - b) = a.
// Use the actual residual in the supporting plane. A poor proposal can
// only cause a refusal. Terms omitted from a plane have zero weight.
template<bool setup = false>
Node profile(const Marks& u, double a, std::vector<double>& weights) {
    double b = .4;
    for (int step = 0; ; ++step) {
        double w = 0, derivative = 0, moment = 0, loss = 0, first = 0;
        if constexpr (setup) weights.clear();
        for (int i = 0; i < n; ++i) {
            const double z = u[i]/a-b;
            if (z > 9) break;
            const double cdf = .5*std::erfc(-z/std::sqrt(2.));
            const double lambda = .39894228040143268*std::exp(-.5*z*z)/cdf;
            if constexpr (setup) weights.push_back(lambda);
            derivative += lambda*(z+lambda);
            w += lambda;
            moment += u[i]*lambda;
            loss -= std::log(cdf);
            if (i < n/2) first = loss;
        }
        if (std::abs(w-a) < 1e-13*a || step == 11) {
            // Sum tangent intercepts psi(z) + lambda*z.
            const double cost = loss + moment/a - w*b - 1024*std::abs(w-a);
            // Even n discarded marks above z=9 cost less than 1e-15.
            return {{moment,cost}, a*b-loss-tail(n,a,b)-1e-15,
                    a*b-first-tail(n/2,a,b)-1e-15};
        }
        b = std::clamp(b+(a-w)/derivative, -10., 20.);
    }
}

struct Screen {
    std::vector<double> widths;
    std::vector<Template> planes;

    Screen() {
        Marks regular;
        for (int i = 0; i < n; ++i) regular[i] = i;
        for (int j = 0; ; ++j) {
            const double a = std::min(large, small*std::exp2(j/2.));
            widths.push_back(a);
            Template plane;
            plane.cost = profile<true>(regular,a,plane.weight).plane.cost;
            planes.push_back(plane);
            if (a == large) break;
        }
    }
};

// Mixing the two supporting planes cancels the displacement term throughout
// the cell. The resulting quadratic bounds width times total gain.
bool excluded(double l, double h, Plane left, Plane right) {
    const double curvature = (h-l)*std::max(0.,right.cost-left.cost);
    return std::max(left.upper(l),right.upper(h)) + .25*curvature < -guard*h;
}

struct Search {
    const Path& path;
    int edges;
    int deepest = 0, calls = 0;
    double witness = 0;
    bool short_witness = false;

    Plane evaluate(double a) {
        ++calls;
        Node total;
        for (int e = 0; e < edges; ++e) {
            std::vector<double> unused;
            const auto q = profile(path[e],a,unused);
            total.plane.moment += q.plane.moment;
            total.plane.cost += q.plane.cost;
            total.gain += q.gain;
            total.short_gain += q.short_gain;
        }
        if (total.gain > guard) {
            witness = total.gain;
            short_witness = total.short_gain > guard;
        }
        return total.plane;
    }

    // True if this whole cell is excluded. Never drop an unresolved cell.
    bool cover(double l, double h, Plane left, Plane right, int level) {
        if (excluded(l,h,left,right)) return true;
        deepest = std::max(deepest,level);
        if (level == depth) return false;
        const double mid = .5*(l+h);
        const auto center = evaluate(mid);
        if (witness) return false;
        const bool low = cover(l,mid,left,center,level+1);
        if (witness) return false;
        const bool high = cover(mid,h,center,right,level+1);
        return low && high;
    }

    bool hard(const Screen& screen) {
        bool complete = true;
        auto left = screen.planes.front().apply(path,edges);
        for (std::size_t j = 1; j < screen.widths.size(); ++j) {
            const double l = screen.widths[j-1], h = screen.widths[j];
            const auto right = screen.planes[j].apply(path,edges);
            if (!excluded(l,h,left,right)) {
                const auto p = evaluate(l);
                if (witness) return false;
                const auto q = evaluate(h);
                if (witness) return false;
                if (!cover(l,h,p,q,0)) complete = false;
                if (witness) return false;
            }
            left = right;
        }
        return complete;
    }
};
} // namespace

int main(int argc, char** argv) {
    const Screen screen;
    if (argc == 1) {
        // Unit spacings beyond a movable first gap. The companion
        // independent score solve puts a contact at the middle value.
        for (double offset : {-1e-6, 0., 1e-6}) {
            Path path{};
            for (int j = 1; j < n; ++j) path[0][j] = 3.880706218124289 + offset + (j-1);
            Search search{path,1};
            const bool hard = search.hard(screen);
            std::cout << offset << ' ' << hard << ' ' << search.witness << ' ' << search.deepest << '\n';
            if (hard != (offset<0) || (search.witness>0) != (offset>0)) return 2;
        }
        return 0;
    }
    if (argc != 4) return 1;
    const int edges = std::atoi(argv[1]), size = std::atoi(argv[2]);
    const auto seed = std::strtoull(argv[3],nullptr,10);
    if ((edges != 1 && edges != 2) || size <= 0) return 1;
    std::mt19937_64 rng(seed);
    std::int64_t hard = 0, soft = 0, short_wins = 0, calls = 0;
    std::array<int,3> refined{};
    int tiny = 0;
    for (int i = 0; i < size; ++i) {
        Path path;
        for (int e = 0; e < edges; ++e) {
            auto& u = path[e];
            u[0] = 0;
            for (int j = 1; j < n; ++j) {
                const double p = ((rng() >> 12)+.5)*0x1p-52;
                u[j] = u[j-1]-std::log(p);
            }
        }
        Search search{path,edges};
        hard += search.hard(screen);
        soft += search.witness > 0;
        short_wins += search.short_witness;
        tiny += search.witness > 0 && search.witness < 1e-5;
        calls += search.calls;
        for (int k = 0; k < 3; ++k) refined[k] += search.deepest >= 4*(k+1);
    }
    std::cout << edges << ',' << seed << ',' << size << ',' << hard << ',' << soft
              << ',' << size-hard-soft << ',' << short_wins << ',' << tiny;
    for (auto count : refined) std::cout << ',' << count;
    std::cout << ',' << calls << '\n';
}
