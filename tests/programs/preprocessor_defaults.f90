! The preprocessor with no -D options: the #ifndef and #else branches.
! SFORT-OPTIONS: -cpp
#include "preprocessor_defs.h"
#define N 3
#  define M (N+1)
#define LONG 1 + \
  2
#define F(a, b) a*b + N
#define SHOW(x) print *, 'x =', x
#ifndef KIND
#define KIND 8
#endif
module preprocessor_defaults_m
implicit none
integer, parameter :: wp = KIND
contains
   integer function twice(i)
      integer, intent(in) :: i
#if defined(FAST) || DEPTH > 1
      twice = i + i
#elif DEPTH == 1
      twice = 2 * i
#else
      twice = -1
#endif
   end function twice
end module preprocessor_defaults_m
program preprocessor_defaults
use preprocessor_defaults_m
implicit none
integer :: N_items = N
real(wp) :: x = 1.5_wp
#ifdef __SFORT__
#endif
print *, N_items, M, LONG ! don't N
print *, N ! it's
print *, F(2, 3), F (4,5), twice(F(1,1))
print *, "it's N", 'say "N"', GREETING
print *, __LINE__, kind(x)
SHOW(N*2)
#if UNDEF_X + 1 == 1 && (7 / 2 == 3) && (-7 % 3 == -1) && (0x1F == 31) && (010 == 8) && ~0 == -1
print *, 'arith ok'
#endif
#if 0 && (1 / 0)
#endif
#if 1 ? 2 : (1/0)
print *, 'ternary'
#endif
#if defined N && defined(M) && !defined(NOPE)
print *, 'both'
#endif
#undef N
#if defined(N)
print *, 'still'
#elif 1
#if 0
print *, 'inner'
#else
print *, 'nested else'
#endif
#else
print *, 'never'
#endif
#ifdef GREETING
#if DEPTH >= 2
print *, 'depth', DEPTH
#endif
#endif
include 'preprocessor_plain.inc'
end program preprocessor_defaults
