/* Make a running R parse numbers as it does where long double is double
 * (arm64 macOS). x86-64 Linux with a shared libR only. The entry points of
 * R_strtod and R_atof are overwritten in the calling process; nothing on disk
 * changes. Run r-no-long-double.R, which compiles and loads this file. */
#include <ctype.h>
#include <math.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <sys/mman.h>
#include <unistd.h>

extern double R_strtod(const char *, char **);
extern double R_atof(const char *);

static double power(double base, int n) {
  double value = 1;
  for (; n; n >>= 1, base *= base)
    if (n & 1) value *= base;
  return value;
}

/* Digits accumulate in a double and the power of ten is applied afterwards,
 * so there are up to three kinds of rounding where strtod has one. */
static double decimal(const char *p, char **end) {
  const char *const start = p;
  double value = 0;
  int digits = 0, exponent = 0, point = 0;
  for (;; ++p) {
    if (*p == '.' && !point) { point = 1; continue; }
    if (!isdigit((unsigned char)*p)) break;
    value = fma(10, value, *p - '0'); /* Clang fuses this on arm64 */
    ++digits;
    exponent -= point;
  }
  if (*p == 'e' || *p == 'E') {
    const char *const sign = p + 1, *const power_digits = sign + (*sign == '-' || *sign == '+');
    if (!isdigit((unsigned char)*power_digits)) { *end = (char *)start; return NAN; }
    exponent += (int)strtol(sign, (char **)&p, 10);
  }
  *end = (char *)p;
  if (exponent + digits < -300) {
    for (int i = 0; i < digits; ++i) value /= 10;
    exponent += digits;
  }
  if (exponent < -307) {
    double factor = 1, base = 10;
    for (int n = -exponent; n; n >>= 1, base *= base)
      if (n & 1) factor /= base;
    return value * factor;
  }
  if (exponent < 0) return value / power(10, -exponent);
  return value == 0 ? 0 : value * power(10, exponent);
}

static double parse(const char *text, char **end) {
  const char *p = text;
  char *stop;
  while (isspace((unsigned char)*p)) ++p;
  const int negative = *p == '-';
  const char *q = p + (*p == '-' || *p == '+');
  double value;
  /* Hexadecimals of at most 53 bits, NaN, Inf and non-numbers: no rounding. */
  if ((isdigit((unsigned char)*q) || (*q == '.' && isdigit((unsigned char)q[1]))) &&
      strncasecmp(q, "0x", 2) != 0) {
    value = decimal(q, &stop);
    if (negative) value = -value;
  } else {
    value = strtod(text, &stop);
  }
  if (end) *end = stop;
  return value;
}

static double parse_all(const char *text) { return parse(text, NULL); }

static void redirect(void *from, void *to) {
  const long page = sysconf(_SC_PAGESIZE);
  void *start = (void *)((uintptr_t)from & ~(uintptr_t)(page - 1));
  unsigned char jump[12] = {0x48, 0xb8, 0, 0, 0, 0, 0, 0, 0, 0, 0xff, 0xe0};
  memcpy(jump + 2, &to, sizeof to);
  if (mprotect(start, 2 * page, PROT_READ | PROT_WRITE | PROT_EXEC)) abort();
  memcpy(from, jump, sizeof jump);
  if (mprotect(start, 2 * page, PROT_READ | PROT_EXEC)) abort();
}

void no_long_double(void) {
  redirect((void *)R_strtod, (void *)parse);
  redirect((void *)R_atof, (void *)parse_all);
}
