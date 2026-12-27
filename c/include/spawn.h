#ifndef SPAWN_H
#define SPAWN_H
#include <sys/types.h>
struct __action { int kind, from, to, way, mode; char *name; };
typedef struct { int count; struct __action *list; } posix_spawn_file_actions_t;
typedef struct { int unused; } posix_spawnattr_t;                 /* without a choice yet */
int posix_spawn(pid_t *process, const char *path, const posix_spawn_file_actions_t *actions, const posix_spawnattr_t *attributes,
                char *const arguments[], char *const variables[]);
int posix_spawnp(pid_t *process, const char *name, const posix_spawn_file_actions_t *actions, const posix_spawnattr_t *attributes,
                 char *const arguments[], char *const variables[]);
int posix_spawn_file_actions_init(posix_spawn_file_actions_t *actions);
int posix_spawn_file_actions_destroy(posix_spawn_file_actions_t *actions);
int posix_spawn_file_actions_adddup2(posix_spawn_file_actions_t *actions, int from, int to);
int posix_spawn_file_actions_addclose(posix_spawn_file_actions_t *actions, int number);
int posix_spawn_file_actions_addopen(posix_spawn_file_actions_t *actions, int number, const char *name, int way, mode_t mode);
int posix_spawn_file_actions_addchdir_np(posix_spawn_file_actions_t *actions, const char *name);
int posix_spawnattr_init(posix_spawnattr_t *attributes);
int posix_spawnattr_destroy(posix_spawnattr_t *attributes);
#endif
