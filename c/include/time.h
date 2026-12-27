#ifndef TIME_H
#define TIME_H
#include <sys/types.h>

typedef long clock_t;
#define CLOCKS_PER_SEC 1000000L
struct tm { int tm_sec, tm_min, tm_hour, tm_mday, tm_mon, tm_year, tm_wday, tm_yday, tm_isdst; };
time_t time(time_t *place);
clock_t clock(void);
#define CLOCK_REALTIME 0
#define CLOCK_MONOTONIC 1
#define CLOCK_PROCESS_CPUTIME_ID 2
int clock_gettime(int clock, struct timespec *result);
int nanosleep(const struct timespec *time, struct timespec *rest);
struct tm *localtime(const time_t *time);
struct tm *gmtime(const time_t *time);
struct tm *localtime_r(const time_t *time, struct tm *result);
struct tm *gmtime_r(const time_t *time, struct tm *result);
time_t mktime(struct tm *parts);
double difftime(time_t a, time_t b);
size_t strftime(char *to, size_t room, const char *format, const struct tm *parts);
char *ctime(const time_t *time);
#endif
