#ifndef SYS_TIME_H
#define SYS_TIME_H
#include <sys/types.h>
#include <sys/select.h>
int gettimeofday(struct timeval *result, void *zone);
int utimes(const char *name, const struct timeval *times);
#endif
