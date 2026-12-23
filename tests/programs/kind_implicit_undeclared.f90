! KIND of a variable declared only by implicit typing, in a declaration's
! kind expression (Fujitsu 0063).
! SFORT-OPTIONS: --implicit-typing
program kind_implicit_undeclared
  character(kind=kind(r8)/4) :: z = 'a'
  integer(kind=kind(i)*2) :: j = 5
  r8 = 1.5
  print *, z, j, kind(j), r8
end program kind_implicit_undeclared
