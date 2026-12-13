! z%re and z%im are the parts of z also where a module has generics named
! REAL, AIMAG and CMPLX (as M_overload's REAL for CLASS(*)).
module mr
  implicit none
  interface real
    module procedure any_to_real
  end interface
  interface aimag
    module procedure any_to_real
  end interface
  interface cmplx
    module procedure any_to_real
  end interface
contains
  elemental function any_to_real(v) result(r)
    class(*), intent(in) :: v
    real :: r
    select type (v)
    type is (integer); r = -1.0
    type is (logical); r = -2.0
    end select
  end function
end module
program complex_part_generic
  use mr
  implicit none
  complex :: z
  z = (11.0, 22.0)
  print *, z%re, z%im, real(3), real(.true.)
  z%im = 5.0
  z%re = -z%im
  print *, z
end program
