/* SPDX-License-Identifier: MIT
 * Loading shared libraries for native modules (see sf_native.f90), and
 * sleeping (the REPL waiting for a background build): the parts of sfort
 * that differ between Windows and other systems. */
#ifdef _WIN32
#include <windows.h>
void *sf_dl_open(const char *path) { return (void *)LoadLibraryA(path); }
void (*sf_dl_sym(void *lib, const char *name))(void) { return (void (*)(void))GetProcAddress((HMODULE)lib, name); }
int sf_dl_windows(void) { return 1; }
void sf_sleep_ms(int ms) { Sleep((DWORD)ms); }
#include <stdlib.h>
void sf_setenv(const char *name, const char *value) { _putenv_s(name, value); }
#else
#include <dlfcn.h>
void *sf_dl_open(const char *path) { return dlopen(path, RTLD_NOW); }
void (*sf_dl_sym(void *lib, const char *name))(void) { return (void (*)(void))dlsym(lib, name); }
int sf_dl_windows(void) { return 0; }
#include <time.h>
void sf_sleep_ms(int ms) { struct timespec t = {ms / 1000, (long)(ms % 1000) * 1000000L}; nanosleep(&t, 0); }
#include <stdlib.h>
void sf_setenv(const char *name, const char *value) { setenv(name, value, 1); }
#endif
