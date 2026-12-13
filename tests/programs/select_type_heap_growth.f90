! A TYPE IS associate name changed after the block makes enough CLASS(*)
! values to grow the heap that holds the selector's value.
program st
  implicit none
  class(*), allocatable :: a, b(:)
  class(*), allocatable :: many(:)
  class(*), allocatable :: c
  integer :: i
  a = 5
  select type (v => a)
  type is (integer)
    do i = 1, 1000
      c = i
      call keep(c)
    end do
    v = v + 1
  end select
  select type (a)
  type is (integer)
    print *, a
  end select
contains
  subroutine keep(x)
    class(*), intent(in) :: x
    class(*), allocatable, save :: store(:)
    class(*), allocatable, save :: s1, s2, s3
    if (.not. allocated(s1)) then
      s1 = x
    else if (.not. allocated(s2)) then
      s2 = x
    end if
    call hold(x)
  end subroutine
  subroutine hold(x)
    class(*), intent(in) :: x
    class(*), pointer :: p
    allocate (p, source=x)
  end subroutine
end program
