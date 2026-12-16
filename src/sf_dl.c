/* SPDX-License-Identifier: MIT
 * Loading shared libraries for native modules (see sf_native.f90),
 * sleeping (the REPL waiting for a background build, gfortran's SLEEP), and
 * the clock and calendar of gfortran's time extensions (ETIME, CTIME,
 * LTIME, ...): the parts of sfort that differ between Windows and other
 * systems, or that standard Fortran lacks. */
#ifdef _WIN32
#include <windows.h>
void *sf_dl_open(const char *path) { return (void *)LoadLibraryA(path); }
void (*sf_dl_sym(void *lib, const char *name))(void) { return (void (*)(void))GetProcAddress((HMODULE)lib, name); }
int sf_dl_windows(void) { return 1; }
void sf_sleep_ms(int ms) { Sleep((DWORD)ms); }
#include <stdlib.h>
void sf_setenv(const char *name, const char *value) { _putenv_s(name, value); }
/* The process's user and system CPU times, in seconds (as libgfortran's
   ETIME takes them). */
void sf_cpu_times(double *user, double *sys) {
    FILETIME c, e, k, u;
    *user = *sys = -1;
    if (!GetProcessTimes(GetCurrentProcess(), &c, &e, &k, &u)) return;
    *user = (double)(((unsigned long long)u.dwHighDateTime << 32) | u.dwLowDateTime) * 1e-7;
    *sys = (double)(((unsigned long long)k.dwHighDateTime << 32) | k.dwLowDateTime) * 1e-7;
}
#include <time.h>
static struct tm *sf_tm(long long t, int local) {
    __time64_t tt = (__time64_t)t;
    return local ? _localtime64(&tt) : _gmtime64(&tt);
}
#else
#include <dlfcn.h>
void *sf_dl_open(const char *path) { return dlopen(path, RTLD_NOW); }
void (*sf_dl_sym(void *lib, const char *name))(void) { return (void (*)(void))dlsym(lib, name); }
int sf_dl_windows(void) { return 0; }
#include <time.h>
void sf_sleep_ms(int ms) { struct timespec t = {ms / 1000, (long)(ms % 1000) * 1000000L}; nanosleep(&t, 0); }
#include <stdlib.h>
void sf_setenv(const char *name, const char *value) { setenv(name, value, 1); }
#include <sys/resource.h>
void sf_cpu_times(double *user, double *sys) {
    struct rusage r;
    *user = *sys = -1;
    if (getrusage(RUSAGE_SELF, &r) != 0) return;
    *user = (double)r.ru_utime.tv_sec + 1e-6 * (double)r.ru_utime.tv_usec;
    *sys = (double)r.ru_stime.tv_sec + 1e-6 * (double)r.ru_stime.tv_usec;
}
static struct tm sf_tm_buf;
static struct tm *sf_tm(long long t, int local) {
    time_t tt = (time_t)t;
    return local ? localtime_r(&tt, &sf_tm_buf) : gmtime_r(&tt, &sf_tm_buf);
}
#endif
/* Seconds since 1970 (C's time). */
long long sf_time_now(void) { return (long long)time(0); }
/* The broken-down time of t, local (local != 0) or UTC, in the order of C's
   struct tm and gfortran's LTIME: second, minute, hour, day of the month,
   month (0 to 11), year less 1900, day of the week (0 Sunday), day of the
   year (0 to 365), daylight saving (1, 0, or -1 unknown). 0 when t cannot
   be converted. */
int sf_time_parts(long long t, int local, int *v) {
    struct tm *p = sf_tm(t, local);
    if (!p) return 0;
    v[0] = p->tm_sec; v[1] = p->tm_min; v[2] = p->tm_hour; v[3] = p->tm_mday; v[4] = p->tm_mon;
    v[5] = p->tm_year; v[6] = p->tm_wday; v[7] = p->tm_yday; v[8] = p->tm_isdst;
    return 1;
}
/* gfortran's ABORT: C's abort, so the exit status is gfortran's (without
   the handler that sfort's own run-time library has for SIGABRT, as
   libgfortran's ABORT does it). */
#include <signal.h>
void sf_abort(void) { signal(SIGABRT, SIG_DFL); abort(); }
