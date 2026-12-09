! A RECURSIVE ELEMENTAL procedure is Fortran 2018.
! SFORT-OPTIONS: -std=f2008
! EXPECT-EXIT: 1
! EXPECT-STDERR: recursive_elemental_f2008.f90:7:1: error: a RECURSIVE ELEMENTAL procedure is Fortran 2018, not allowed with -std=f2008
program recursive_elemental_f2008
end program recursive_elemental_f2008
recursive elemental integer function f(n)
integer, intent(in) :: n
f = n
end function f
