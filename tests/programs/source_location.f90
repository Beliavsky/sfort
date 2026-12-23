! PROCEDURE_NAME, SOURCE_FILE and SOURCE_LINE of ISO_FORTRAN_ENV (Fortran
! 2028, draft 26-007r1, 17.10.2): gfortran does not have them yet, so the
! output is in the .out file, as the draft's rules and examples give it.
module srcloc_m
  use, intrinsic :: iso_fortran_env, only: procedure_name, source_line
  implicit none
  character(*), parameter :: mod_name = procedure_name()
  character(*), parameter :: full_mod_name = procedure_name(.true.)
contains
  subroutine s()
    print *, procedure_name(), ' ', procedure_name(.true.)
    call inner()
  contains
    subroutine inner()
      print *, procedure_name(context=.true.), source_line()
    end subroutine inner
  end subroutine s
  subroutine show(k)
    logical, intent(in) :: k
    print *, '[', procedure_name(k), ']', len(procedure_name(k))
  end subroutine show
end module srcloc_m

integer function ext()
  use iso_fortran_env
  implicit none
  print *, procedure_name(), ' ', procedure_name(.true.)
  ext = source_line()
end function ext

program source_location
  use srcloc_m
  use iso_fortran_env, only: pn => procedure_name, source_file
  implicit none
  integer, external :: ext
  integer :: line
  logical :: yes
  print *, mod_name, ' ', full_mod_name, len(full_mod_name)
  call s()
  yes = .true.
  call show(yes)
  call show(.not. yes)
  line = ext()
  print *, line
  print *, pn(), ' ', pn(.true.), ' ', source_file(), ' ', source_line()
  call here()
contains
  subroutine here()
    print *, pn(.true.)
  end subroutine here
end program source_location
