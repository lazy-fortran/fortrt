#ifndef MATH_H
#define MATH_H
#define HUGE_VAL 1e999
double fabs(double x);
double floor(double x);
double ceil(double x);
double fmod(double x, double y);
double ldexp(double x, int n);
double frexp(double x, int *n);
double sqrt(double x);
double exp(double x);
double log(double x);
double pow(double x, double y);
double log2(double x);
double log10(double x);
double sin(double x);
double cos(double x);
double tan(double x);
double asin(double x);
double acos(double x);
double atan(double x);
double atan2(double y, double x);
double sinh(double x);
double cosh(double x);
double tanh(double x);
double modf(double x, double *whole);
#endif
