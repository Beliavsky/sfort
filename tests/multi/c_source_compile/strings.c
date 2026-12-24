/* The length of a C string from main.f90 (through BIND(C)). */
#include <string.h>

int c_length(const char *s)
{
    return (int) strlen(s);
}
