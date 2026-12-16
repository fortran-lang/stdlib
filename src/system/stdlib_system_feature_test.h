#ifndef STDLIB_SYSTEM_FEATURE_TEST_H
#define STDLIB_SYSTEM_FEATURE_TEST_H

/*
 * Feature-test macros must be defined before any system header is included.
 * This header intentionally includes no other headers.
 */
#if !defined(_WIN32)
#  if !defined(_POSIX_C_SOURCE)
#    define _POSIX_C_SOURCE 200809L
#  endif
#  if !defined(_DEFAULT_SOURCE)
#    define _DEFAULT_SOURCE 1
#  endif
#  if defined(__APPLE__) && !defined(_DARWIN_C_SOURCE)
#    define _DARWIN_C_SOURCE 1
#  endif
#endif

#endif /* STDLIB_SYSTEM_FEATURE_TEST_H */
