! ELEMENTAL functions with a CLASS(*) dummy called with arrays: constructors,
! variables of rank 1 and 2, sections, expressions, in reductions (as
! M_overload's dble([.false., .true.])).
module me
  implicit none
  interface dble
    module procedure any_to_double
  end interface
contains
  elemental function any_to_double(v) result(d)
    class(*), intent(in) :: v
    double precision :: d
    d = -9
    select type (v)
    type is (integer); d = v
    type is (real); d = v
    type is (logical); d = merge(1.0d0, 0.0d0, v)
    type is (character(len=*)); d = len(v)
    end select
  end function
end module
program elemental_class_star_arrays
  use me
  implicit none
  integer :: ia(3) = [1, 2, 3]
  real :: ra(2, 2)
  character(len=4) :: ca(2) = ['ab  ', 'cdef']
  ra = reshape([1.5, 2.5, 3.5, 4.5], [2, 2])
  print *, dble([.false., .true., .false.])
  print *, dble(ia)
  print *, dble(ra)
  print *, dble(ia(2:3)) + 1
  print *, any_to_double(ca)
  print *, sum(dble(ia * 2))
end program
