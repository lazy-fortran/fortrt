#ifndef UNISTD_H
#define UNISTD_H
#include <sys/types.h>
#define STDIN_FILENO 0
#define STDOUT_FILENO 1
#define STDERR_FILENO 2
#define F_OK 0
#define X_OK 1
#define W_OK 2
#define R_OK 4
#ifndef SEEK_SET
#define SEEK_SET 0
#define SEEK_CUR 1
#define SEEK_END 2
#endif
ssize_t read(int number, void *to, size_t bytes);
ssize_t write(int number, const void *from, size_t bytes);
off_t lseek(int number, off_t place, int origin);
int close(int number);
int unlink(const char *name);
int chown(const char *name, uid_t user, gid_t group);
int access(const char *name, int rights);
int execvp(const char *path, char *const *arguments);
char *getcwd(char *name, size_t room);
int isatty(int number);
pid_t getpid(void);
uid_t getuid(void);
gid_t getgid(void);
int getpagesize(void);
int mkstemp(char *name);
int mkstemps(char *name, int behind);
extern char **environ;
void _exit(int status);
ssize_t pread(int number, void *to, size_t bytes, off_t place);
ssize_t pwrite(int number, const void *from, size_t bytes, off_t place);
int fsync(int number);
int fdatasync(int number);
int ftruncate(int number, off_t length);
int truncate(const char *name, off_t length);
int dup(int number);
int dup2(int number, int other);
int pipe(int *numbers);
int rmdir(const char *name);
int chdir(const char *name);
int link(const char *old, const char *new_name);
int symlink(const char *to, const char *name);
ssize_t readlink(const char *name, char *to, size_t room);
int fchown(int number, uid_t user, gid_t group);
uid_t geteuid(void);
gid_t getegid(void);
pid_t getppid(void);
pid_t getpgrp(void);
pid_t setsid(void);
int setpgid(pid_t process, pid_t group);
pid_t tcgetpgrp(int number);
int tcsetpgrp(int number, pid_t group);
char *ttyname(int number);
unsigned sleep(unsigned seconds);
int usleep(unsigned microseconds);
unsigned alarm(unsigned seconds);
int pause(void);
long sysconf(int name);
#define _SC_ARG_MAX 0
#define _SC_CLK_TCK 2
#define _SC_OPEN_MAX 4
#define _SC_PAGESIZE 30
#define _SC_PAGE_SIZE 30
#define _SC_NPROCESSORS_ONLN 84
#endif
