! A recursive procedure with a CLASS(*) array dummy: its frame's copy of the
! dummy is a CLASS(*) array too (M_strings' str_one).
program class_star_array_recursive
  implicit none
  call show([1, 2, 3], 2)
contains
  recursive subroutine show(generic, depth)
    class(*), intent(in) :: generic(:)
    integer, intent(in) :: depth
    select type (generic)
    type is (integer); print *, depth, generic
    end select
    if (depth > 0) call show(generic, depth - 1)
  end subroutine
end program
