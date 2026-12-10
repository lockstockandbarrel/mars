#include <sys/types.h>
#include <sys/stat.h>

#ifdef _WIN32
#define STAT_STRUCT struct _stat
#define STAT_FUNC   _stat
#else
#define STAT_STRUCT struct stat
#define STAT_FUNC   stat
#endif

int c_get_mtime(const char *fname, long *mtime) {
    STAT_STRUCT st;
    if (STAT_FUNC(fname, &st) != 0) {
        *mtime = -1;
        return -1;
    }
    *mtime = (long)st.st_mtime;
    return 0;
}
