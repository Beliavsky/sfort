! An OPTIONAL CLASS(*) ALLOCATABLE dummy, present or not.
module m
contains
  subroutine get(raw, src)
    class(*), allocatable, intent(out), optional :: raw
    class(*), intent(in) :: src
    if (present(raw)) then
      allocate(raw, source=src)
    end if
  end subroutine
end module
program p
  use m
  class(*), allocatable :: x
  call get(src=3)
  call get(x, 4)
  select type (x)
  type is (integer)
    print *, x
  end select
end program
