/* File system calls behind Lib_AtomicFile (POSIX): the Fortran standard has none of them. Each function returns 0, or the
   errno of the call that failed. In C, not C++: a C++ object would make CMake link the Fortran programs that use ORION with
   the C++ compiler. */
#define _POSIX_C_SOURCE 200809L
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

/* Force the data of a file, or the entries of a directory, to the disk. A file system without this service (EINVAL,
   ENOTSUP) is not an error. */
int orion_fsync_path(const char *path)
{
  int err = 0;
  int fd = open(path, O_RDONLY);
  if (fd < 0) return errno;
  if (fsync(fd) != 0 && errno != EINVAL && errno != ENOTSUP) err = errno;
  if (close(fd) != 0 && err == 0) err = errno;
  return err;
}

int orion_rename(const char *from, const char *to)
{
  return rename(from, to) == 0 ? 0 : errno;
}

int orion_unlink(const char *path)
{
  return unlink(path) == 0 ? 0 : errno;
}

/* 1 when the path is something that a rename must not replace: a symbolic link (its target would keep the old data), a pipe,
   a device. 0 for a regular file and for a path that does not exist. */
int orion_not_replaceable(const char *path)
{
  struct stat st;
  if (lstat(path, &st) != 0) return 0;
  return S_ISREG(st.st_mode) ? 0 : 1;
}

/* The size of a regular file, or of the one a symbolic link leads to [bytes]; -1 for a pipe, a device, or no file. */
long long orion_file_size(const char *path)
{
  struct stat st;
  if (stat(path, &st) != 0 || !S_ISREG(st.st_mode)) return -1;
  return (long long)st.st_size;
}

/* Whether name is <stem><anything>.part or <stem><anything>.part.<ext>, ext without a dot. */
static int is_part(const char *name, const char *stem)
{
  static const char mark[] = ".part";
  const size_t n = strlen(name), s = strlen(stem), m = sizeof mark - 1;
  const char *dot;
  if (n < s + m || strncmp(name, stem, s) != 0) return 0;
  if (strcmp(name + n - m, mark) == 0) return 1;
  dot = strrchr(name, '.');
  if (dot == NULL || dot[1] == '\0' || (size_t)(dot - name) < s + m) return 0;
  return strncmp(dot - m, mark, m) == 0;
}

/* Remove the regular files of the directory dir that is_part finds. Returns the number of files removed. */
int orion_clean_parts(const char *dir, const char *stem)
{
  int removed = 0;
  struct dirent *e;
  DIR *d = opendir(dir);
  if (d == NULL) return 0;
  while ((e = readdir(d)) != NULL) {
    struct stat st;
    size_t len;
    char *path;
    if (!is_part(e->d_name, stem)) continue;
    len = strlen(dir) + strlen(e->d_name) + 2;
    path = malloc(len);
    if (path == NULL) break;
    snprintf(path, len, "%s/%s", dir, e->d_name);
    if (lstat(path, &st) == 0 && S_ISREG(st.st_mode) && unlink(path) == 0) ++removed;
    free(path);
  }
  closedir(d);
  return removed;
}
