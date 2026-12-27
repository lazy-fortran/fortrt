#ifndef DIRENT_H
#define DIRENT_H
#include <sys/types.h>
typedef struct __folder DIR;
struct dirent { ino_t d_ino; unsigned char d_type; char d_name[256]; };
DIR *opendir(const char *name);
struct dirent *readdir(DIR *folder);
int closedir(DIR *folder);
void rewinddir(DIR *folder);
int dirfd(DIR *folder);
#define DT_UNKNOWN 0
#define DT_FIFO 1
#define DT_CHR 2
#define DT_DIR 4
#define DT_REG 8
#define DT_LNK 10
#endif
