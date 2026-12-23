! -Wmerge-guard: MERGE evaluates all its arguments, so its mask does not keep
! TSOURCE from dividing by zero.
program warn_merge_guard
  implicit none
  integer :: n, k
  n = 4
  k = merge(12/n, 0, n /= 0)
  print *, k
end program warn_merge_guard
! SFORT-OPTIONS: -Wmerge-guard
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_merge_guard.f90:7:7: warning: MERGE evaluates all its arguments: TSOURCE divides by "n", which MASK tests; use an IF statement or a conditional expression instead [-Wmerge-guard]
