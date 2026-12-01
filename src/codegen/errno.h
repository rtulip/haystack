// hay_errno.h
#ifndef HAY_ERRNO_H
#define HAY_ERRNO_H

#include <errno.h>

static inline int haystack_errno(void) {
    return errno;
}

static inline void haystack_set_errno(int value) {
    errno = value;
}

#endif