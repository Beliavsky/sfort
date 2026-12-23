! PROCEDURE_NAME (Fortran 2028, draft 26-007r1) in more kinds of unit: a
! procedure with BIND(C, NAME=) (its binding name, as written, after "="),
! an external procedure and its internal one, a reference in a statement
! function, and an unnamed main program ("MAIN PROGRAM"). gfortran does not
! have PROCEDURE_NAME yet: the output is in the .out file.
module unitname_m
  use, intrinsic :: iso_fortran_env, only: procedure_name
  implicit none
contains
  subroutine s2() bind(c, name='qQ')
    print *, procedure_name(), ' ', procedure_name(.true.)
  end subroutine s2
end module unitname_m

subroutine outer() bind(c, name='Outer_C')
  use, intrinsic :: iso_fortran_env, only: procedure_name
  implicit none
  print *, procedure_name(.true.)
  call in()
contains
  subroutine in()
    print *, procedure_name(.true.)
  end subroutine in
end subroutine outer

use unitname_m
implicit none
interface
  subroutine outer() bind(c, name='Outer_C')
  end subroutine outer
end interface
integer :: i, name_len
name_len(i) = len(procedure_name(.true.)) + i
call s2()
call outer()
print *, procedure_name(), ' ', name_len(0)
end
! BACKEND-SKIP: the backend copies BIND(C) procedures and interface bodies as written, with references gfortran lacks
