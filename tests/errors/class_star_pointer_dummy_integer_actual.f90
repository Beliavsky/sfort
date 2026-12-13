module m
contains
  subroutine point(p)
    class(*), pointer, intent(out) :: p
    nullify(p)
  end subroutine
end module
program p
  use m
  integer, pointer :: i
  call point(i)
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_pointer_dummy_integer_actual.f90:11:14: error: argument "p" of "point" is a POINTER CLASS(*) dummy, so it must be a POINTER CLASS(*) variable
