#ifndef SYS_SELECT_H
#define SYS_SELECT_H
#include <sys/types.h>
#define FD_SETSIZE 1024
typedef struct { unsigned long bits[FD_SETSIZE / 64]; } fd_set;
#define FD_SET(n, set) ((set)->bits[(n) / 64] |= 1UL << (n) % 64)
#define FD_CLR(n, set) ((set)->bits[(n) / 64] &= ~(1UL << (n) % 64))
#define FD_ISSET(n, set) ((int)((set)->bits[(n) / 64] >> (n) % 64 & 1))
#define FD_ZERO(set) do { int __i; for (__i = 0; __i < FD_SETSIZE / 64; __i++) (set)->bits[__i] = 0; } while (0)
int select(int count, fd_set *reads, fd_set *writes, fd_set *others, struct timeval *time);
#endif
