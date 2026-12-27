/* The few functions for real numbers that compilers and small programs need. pow is exact for small integer powers and otherwise
   good to about 1e-15 of its value. */
#include <math.h>

union real {
  double value;
  unsigned long bits;
};

double fabs(double x) { return x < 0 ? -x : x == 0 ? 0 : x; }

double floor(double x)
{
  double whole;
  if (!(fabs(x) < 4503599627370496.0) || x == 0) return x;
  whole = (long)x;
  if (whole > x) return whole - 1;
  return whole == 0 && x < 0 ? -0.0 : whole;
}

double ceil(double x) { return -floor(-x); }

double frexp(double x, int *n)
{
  union real r;
  int exponent;
  r.value = x;
  exponent = r.bits >> 52 & 2047;
  *n = 0;
  if (x == 0 || exponent == 2047) return x;
  if (exponent == 0) {
    r.value = x * 18014398509481984.0;           /* 2^54 */
    exponent = (int)(r.bits >> 52 & 2047) - 54;
  }
  *n = exponent - 1022;
  r.bits = (r.bits & ~(2047UL << 52)) | 1022UL << 52;
  return r.value;
}

double ldexp(double x, int n)
{
  union real r;
  if (n > 2200) n = 2200;
  if (n < -2200) n = -2200;
  for (; n > 1000; n -= 1000) x *= 1.0715086071862673e301;           /* 2^1000 */
  if (n < -1000) {                               /* one step only may round */
    int m;
    x = frexp(x, &m);
    n += m;
    if (n < -1080) return x * 0;
    if (n < -1000) {
      r.bits = (unsigned long)(1023 + n + 500) << 52;
      x *= r.value;
      r.bits = (unsigned long)(1023 - 500) << 52;
      return x * r.value;
    }
  }
  r.bits = (unsigned long)(1023 + n) << 52;
  return x * r.value;
}

double fmod(double x, double y)
{
  double a = fabs(x), b = fabs(y), part;
  int n, m;
  if (!(b > 0) || a - a != 0) return (x * y) / (x * y);
  if (b - b != 0) return x;
  frexp(b, &m);
  while (a >= b) {
    frexp(a, &n);
    part = ldexp(b, n - m);
    if (part > a) part = ldexp(b, n - m - 1);
    a -= part;
  }
  return x < 0 ? -a : a;
}

double sqrt(double x)
{
  double r, old;
  int n;
  if (!(x > 0) || x - x != 0) return x < 0 ? (x - x) / (x - x) : x;
  frexp(x, &n);
  r = ldexp(1, (n + 1) / 2);
  do {
    old = r;
    r = (r + x / r) / 2;
  } while (r < old);
  return old;
}

double log(double x)                /* natural */
{
  double term, square, sum = 0;
  int n, k;
  x = frexp(x, &n);
  if (x < 0.70710678118654752) x *= 2, n--;
  x = (x - 1) / (x + 1);
  square = x * x;
  for (term = x, k = 1; k < 40; k += 2, term *= square) sum += term / k;
  return 2 * sum + n * 0.69314718055994531;
}

double exp(double x)
{
  double term = 1, sum = 1;
  int n, k;
  if (x > 710) return HUGE_VAL;
  if (x < -750) return 0;
  n = floor(x / 0.69314718055994531 + 0.5);
  x = x - n * 0.693145751953125 - n * 1.4286068203094173e-06;
  for (k = 1; k < 20; k++) sum += term *= x / k;
  return ldexp(sum, n);
}

double pow(double x, double y)
{
  double r = 1, base = x;
  long n;
  if (y == 0 || x == 1) return 1;
  if (floor(y) == y && fabs(y) < 1024) {
    for (n = fabs(y); n; n >>= 1, base *= base) if (n & 1) r *= base;
    return y < 0 ? 1 / r : r;
  }
  if (x == 0) return y > 0 ? 0 : HUGE_VAL;
  if (x < 0) {
    if (floor(y) != y) return (x - x) / (x - x);
    r = exp(y * log(-x));
    return fmod(y, 2) == 0 ? r : -r;
  }
  return exp(y * log(x));
}

double modf(double x, double *whole)
{
  double part;
  *whole = x < 0 ? ceil(x) : floor(x);
  part = x == *whole ? 0 : x - *whole;           /* also for an infinite x */
  return part == 0 && x < 0 ? -0.0 : part;
}

/* The logarithm of a power of the base is exact */
double log2(double x)
{
  int n;
  double part = frexp(x, &n);
  if (!(x > 0) || x - x != 0) return log(x);
  if (part < 0.70710678118654752) part *= 2, n--;
  return n + log(part) * 1.4426950408889634;
}

double log10(double x)
{
  double result = log(x) * 0.4342944819032518, near = floor(result + 0.5);
  if (fabs(result - near) < 1e-13 && near >= 0 && near < 23 && pow(10, near) == x) return near;
  return result;
}

/* sin or cos of x + rest, at most pi/4 */
static double wave(double x, double rest, int is_cos)
{
  double square = x * x, term = is_cos ? 1 : x, sum = 0;
  int k;
  for (k = is_cos ? 1 : 2; k < 20; k += 2) {
    term *= -square / (k * (k + 1));
    sum += term;
  }
  if (is_cos) return 1 - (square / 2 - (sum + square / 2 - x * rest));
  return x + (sum + rest * (1 - square / 2));
}

/* Subtracts the nearest multiple of pi/2, which is given by its number. pi/2 in three parts of 33 bits and a rest: good to the last
   digit up to about 1e6, further away the error grows with x */
static double turn(double x, double *rest, long *quarter)
{
  double n = floor(x * 0.6366197723675814 + 0.5), r, a, b;
  *quarter = fabs(n) < 9e18 ? (long)n : 0;
  r = x - n * 1.5707963267341256;
  a = n * 6.077100506303966e-11;
  b = r - a;
  *rest = (r - b) - a - n * 2.0222662487959506e-21;
  r = b + *rest;
  *rest = (b - r) + *rest;
  return r;
}

static double quarter_wave(double x, int more)
{
  double rest, r;
  long quarter;
  if (x - x != 0) return x - x;
  r = turn(x, &rest, &quarter);
  quarter += more;
  r = wave(r, rest, quarter & 1);
  return quarter & 2 ? -r : r;
}

double sin(double x) { return x == 0 ? x : quarter_wave(x, 0); }
double cos(double x) { return quarter_wave(x, 1); }
double tan(double x) { return x == 0 ? x : sin(x) / cos(x); }

/* atan x = atan c + atan ((x - c) / (1 + x c)) with c = 1/2, 1 or 3/2, then a series up to about 1/4 */
double atan(double x)
{
  static const double whole[4] = { 0.4636476090008061, 0.7853981633974483, 0.982793723247329, 1.5707963267948966 };
  static const double rest[4] = { 2.2698777452961687e-17, 3.061616997868383e-17, 1.3903311031230998e-17, 6.123233995736766e-17 };
  double a = fabs(x), square, power, sum = 0;
  int k, place = -1;
  if (x != x || x == 0) return x;
  if (a > 2.4375) place = 3, a = -1 / a;
  else if (a > 1.1875) place = 2, a = (a - 1.5) / (1 + 1.5 * a);
  else if (a > 0.6875) place = 1, a = (a - 1) / (a + 1);
  else if (a > 0.4375) place = 0, a = (2 * a - 1) / (2 + a);
  square = a * a;
  for (power = 1, k = 3; k < 50; k += 2) {
    power *= -square;
    sum += power / k;
  }
  a = place < 0 ? a + a * sum : whole[place] + (a * sum + rest[place] + a);
  return x < 0 ? -a : a;
}

double atan2(double y, double x)
{
  union real sign;
  double pi = 3.141592653589793, r;
  int is_negative;
  if (x != x || y != y) return x + y;
  sign.value = x;
  is_negative = sign.bits >> 63;
  sign.value = y;
  if (y == 0) r = is_negative ? pi : 0;
  else if (x == 0) r = pi / 2;
  else if (x - x != 0) r = y - y != 0 ? (is_negative ? 3 * pi / 4 : pi / 4) : is_negative ? pi : 0;
  else if (y - y != 0) r = pi / 2;
  else {
    r = atan(fabs(y / x));
    if (is_negative) r = pi - (r - 1.2246467991473532e-16);
  }
  return sign.bits >> 63 ? -r : r;
}

double asin(double x)
{
  if (fabs(x) > 1) return (x - x) / (x - x);
  if (fabs(x) < 1e-8) return x;
  return atan2(x, sqrt((1 - x) * (1 + x)));
}

double acos(double x)
{
  if (fabs(x) > 1) return (x - x) / (x - x);
  return 2 * atan2(sqrt(1 - x), sqrt(1 + x));
}

double sinh(double x)
{
  double square = x * x, term = x, sum = x, half;
  int k;
  if (fabs(x) < 1) {
    for (k = 2; k < 22; k += 2) sum += term *= square / (k * (k + 1));
    return sum;
  }
  half = exp(fabs(x) / 2);
  half = half / 2 * half - 0.5 / half / half;
  return x < 0 ? -half : half;
}

double cosh(double x)
{
  double half = exp(fabs(x) / 2);
  return half / 2 * half + 0.5 / half / half;
}

double tanh(double x)
{
  if (fabs(x) > 22) return x < 0 ? -1 : 1;
  return sinh(x) / cosh(x);
}
