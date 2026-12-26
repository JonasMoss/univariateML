// One shape rectangle per invocation. Binary64 input and output.
#include "mode_profile.hpp"
#include <fstream>

int main(int argc, char **argv) try {
#ifdef __FAST_MATH__
  return 1;
#endif
  check(argc == 3 && numeric_limits<double>::is_iec559 &&
        numeric_limits<double>::digits == 53 && fegetround() == FE_TONEAREST);
  ifstream in(argv[1], ios::binary);
  ofstream out(argv[2], ios::binary);
  auto read = [&]() {
    double v;
    check(bool(in.read(reinterpret_cast<char *>(&v), sizeof v)) && isfinite(v));
    return v;
  };
  auto write = [&](double v) {
    check(bool(out.write(reinterpret_cast<const char *>(&v), sizeof v)));
  };
  auto interval = [&]() {
    double lo = read();
    return I(lo, read());
  };
  double n = read(), bins = read();
  check(n >= 3 && n <= 10000 && floor(n) == n);
  I a = interval(), b = interval(), strip = interval();
  vector<double> x(n);
  for (double &y : x) y = read();
  mode_profile::Sample sample(x);
  if (bins == 32) write(sample.bound<32>(a, b, strip));
  else if (bins == 64) write(sample.bound<64>(a, b, strip));
  else if (bins == 128) write(sample.bound<128>(a, b, strip));
  else if (bins == 256) write(sample.bound<256>(a, b, strip));
  else return 1;
  while (in.peek() != EOF) {
    double t = read();
    write(sample.witness(a, b, t, read()));
  }
  out.close();
  check(bool(out));
} catch (const exception &) {
  return 1;
}
