! An undefined variable or element may be passed to an INTENT(OUT) CLASS(*)
! dummy, which SELECT TYPE then defines (as M_CLI2's get_args does); a
! CHARACTER actual brings its length.
module class_star_intent_out_undefined_m
  implicit none
contains
  subroutine get(name, g)
    character(len=*), intent(in) :: name
    class(*), intent(out) :: g
    select type (g)
    type is (integer); g = len(name)
    type is (real); g = 1.5*len(name)
    type is (logical); g = .true.
    type is (character(len=*)); g = name//'!'
    end select
  end subroutine
end module
program class_star_intent_out_undefined
  use class_star_intent_out_undefined_m
  implicit none
  integer :: x, v(2)
  real :: y
  logical :: l
  character(len=6) :: t
  call get('abc', x)
  call get('abcd', y)
  call get('z', l)
  call get('hello', t)
  call get('pq', v(2))
  print *, x, y, l, '[', t, ']', v(2)
end program
