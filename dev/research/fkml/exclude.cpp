#include "stationary.hpp"

int main(int argc, char **argv) try {
  asymmetric = argc == 2 && string(argv[1]) == "edge";
  check(argc == 1 || asymmetric);
  check(numeric_limits<double>::is_iec559 && numeric_limits<double>::digits == 53 &&
        fegetround() == FE_TONEAREST);
#ifdef __FAST_MATH__
  check(false);
#endif
  // The global prerequisites refer to the exact dyadic samples
  // from shape_cover.py, supplied by verify.sh.
  vector<long long> x(16383);
  for (auto &a : x)
    check(bool(cin >> a) && abs(double(a)) < 0x1p38);
  for (size_t i = 0; i < x.size(); ++i) {
    check((asymmetric || x[i] == -x[x.size() - 1 - i]) && (!i || x[i] > x[i - 1]));
    ticks[1].push_back((I(x.back()) - x[x.size() - 1 - i]) / (x.back() - x.front()));
    ticks[0].push_back((I(x[i]) - x.front()) / (x.back() - x.front()));
  }
  reflection = !asymmetric;
  I l = .01070245688743 + sym(.000019), A = 1.98708224416 + sym(.000099);
  local_box = asymmetric ? V{0, .011158942144912 + sym(.000019), 1, 1.99126414449 + sym(.000099)}
                         : V{l, l, A, A};
  const I gap = hull(.00001, .036), reciprocal = hull(1.889, 2.123);
  if (asymmetric) {
    I right = hull(.00001, .046), B = hull(1.906, 2.166);
    solve({0, right, 1, B}, 0, true);
    check(inside > 0);
    cout << "Left contact: " << calls << " nodes, " << inside << " inside local box\n";
    auto before = calls;
    solve({I(0, .00073), right, I(1, 1.088), B}, 0);
    cout << "Open square: " << calls - before << " nodes\n";
  } else
    solve({gap, gap, reciprocal, reciprocal}, 0);
  check(inside > 0 && rejected > 0);
  cout << "Stationary exclusion passed: " << calls << " nodes, " << rejected << " excluded, "
       << reflected << " reflected, " << inside << " inside local box\n";
} catch (const exception &error) {
  cerr << error.what() << '\n';
  return 1;
}
