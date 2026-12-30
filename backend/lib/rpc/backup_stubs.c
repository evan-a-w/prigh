#include <sys/statvfs.h>
#include <fcntl.h>
#include <unistd.h>
#include <caml/mlvalues.h>
#include <caml/fail.h>

CAMLprim value prigh_backup_free(value path)
{
    struct statvfs fs;
    if (statvfs(String_val(path), &fs)) caml_failwith("backup space check");
    return Val_long(fs.f_bavail * (uint64_t)fs.f_frsize / 1048576);
}

CAMLprim value prigh_backup_open(value path)
{
    int fd = open(String_val(path), O_RDONLY | O_NONBLOCK | O_NOFOLLOW | O_CLOEXEC);
    if (fd < 0) caml_failwith("backup open");
    return Val_int(fd);
}
