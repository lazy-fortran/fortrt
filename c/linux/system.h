/* Calls of Linux by the numbers and structures of x86-64. A negative answer is an error */
#ifndef SYSTEM_H
#define SYSTEM_H
long _ffc_linux(long number, long a, long b, long c, long d, long e, long f);
void *_ffc_get_memory(long bytes);
void _ffc_stop_program(int status);
long __call(long number, long a, long b, long c);          /* with errno and -1 for an error */
long __call6(long number, long a, long b, long c, long d, long e, long f);
void __flush_all(void);

enum { c_read, c_write, c_open, c_close, c_stat, c_fstat, c_lstat, c_poll, c_lseek, c_sigaction = 13, c_sigprocmask, c_ioctl = 16,
       c_pread, c_pwrite, c_access = 21, c_pipe, c_select, c_dup = 32, c_dup2, c_pause, c_nanosleep, c_alarm = 37, c_getpid = 39,
       c_wait4 = 61, c_kill, c_uname, c_fcntl = 72, c_fsync = 74, c_truncate = 76, c_ftruncate, c_getcwd = 79, c_chdir, c_rename = 82,
       c_mkdir, c_rmdir, c_link = 86, c_unlink, c_symlink, c_readlink, c_chmod, c_fchmod, c_chown, c_fchown, c_umask = 95, c_getrusage = 98, c_getuid = 102,
       c_getgid = 104, c_geteuid = 107, c_getegid, c_setpgid, c_getppid, c_getpgrp, c_setsid, c_getdents = 217, c_clock_gettime = 228,
       c_utimensat = 280, c_getrandom = 318, c_spawn = 1000000, c_arguments };
#endif
