/* SPDX-License-Identifier: MIT
 * Loading shared libraries for native modules (see sf_native.f90): the one
 * part of sfort that differs between Windows and other systems. */
#ifdef _WIN32
#include <windows.h>
void *sf_dl_open(const char *path) { return (void *)LoadLibraryA(path); }
void (*sf_dl_sym(void *lib, const char *name))(void) { return (void (*)(void))GetProcAddress((HMODULE)lib, name); }
int sf_dl_windows(void) { return 1; }
#else
#include <dlfcn.h>
void *sf_dl_open(const char *path) { return dlopen(path, RTLD_NOW); }
void (*sf_dl_sym(void *lib, const char *name))(void) { return (void (*)(void))dlsym(lib, name); }
int sf_dl_windows(void) { return 0; }
#endif
