/* C functions for sfort --c-interfaces: scalars, arrays, strings, structures, an
   enumeration, a typedef, a function pointer, an opaque pointer; and what it
   leaves out (a static function, a variadic function, a union). */
#include <stdio.h>
#include <string.h>
#include <stdint.h>
#include <stdarg.h>

#define NAME_LEN 16

typedef double real_t;

struct point {
    double x, y;
};

typedef struct {
    int id;
    char name[NAME_LEN];
    struct point where;
} item_t;

enum color { RED, GREEN = 5, BLUE };

struct opaque;

union number { int i; double d; };

double c_sum(const double *x, int n)
{
    double s = 0;
    for (int i = 0; i < n; i++) s += x[i];
    return s;
}

void c_scale(double x[], int n, real_t f)
{
    for (int i = 0; i < n; i++) x[i] *= f;
}

int c_length(const char *s) { return (int) strlen(s); }

void c_get(int *n) { *n = 42; }

struct point c_mid(struct point a, struct point b)
{
    struct point m = {(a.x + b.x) / 2, (a.y + b.y) / 2};
    return m;
}

void c_move(struct point *p, double dx) { p->x += dx; }

double c_norm2(const struct point *p) { return p->x * p->x + p->y * p->y; }

void c_label(item_t *it, int id)
{
    it->id = id;
    strcpy(it->name, "item");
}

int64_t c_big(uint32_t a) { return (int64_t) a * 3; }

double c_apply(double (*f)(double), double x) { return f(x); }

struct opaque *c_open(void) { return 0; }

int c_color(enum color c) { return (int) c; }

static int helper(int a) { return a; }

int c_log(const char *fmt, ...) { return 0; }

double c_first(union number u) { return u.d; }

int c_count(void);
int c_count(void) { return 3; }
