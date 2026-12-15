! Generic procedures and generic bindings whose specifics differ in the type
! of a POINTER scalar dummy (fhash's get_ptr), and one that tells a POINTER
! scalar from a POINTER array.
module gm
  use iso_fortran_env, only: int32, int64
  implicit none
  integer(int32), target :: a = 3, arr(3) = [1, 2, 3]
  integer(int64), target :: b = 4
  type :: t
    integer(int32), pointer :: p32 => null()
    integer(int64), pointer :: p64 => null()
  contains
    procedure :: get32, get64
    generic :: get_ptr => get32, get64
  end type
  interface take
    module procedure take32, take64, take_arr
  end interface
contains
  subroutine get32(x, k, v)
    class(t), intent(in) :: x
    integer, intent(in) :: k
    integer(int32), pointer, intent(out) :: v
    v => x%p32
  end subroutine
  subroutine get64(x, k, v)
    class(t), intent(in) :: x
    integer, intent(in) :: k
    integer(int64), pointer, intent(out) :: v
    v => x%p64
  end subroutine
  subroutine take32(v)
    integer(int32), pointer, intent(out) :: v
    v => a
  end subroutine
  subroutine take64(v)
    integer(int64), pointer, intent(out) :: v
    v => b
  end subroutine
  subroutine take_arr(v)
    integer(int32), pointer, intent(out) :: v(:)
    v => arr
  end subroutine
end module
program p
  use gm
  type(t) :: x
  integer(int32), pointer :: g32, h32, v(:)
  integer(int64), pointer :: g64, h64
  x%p32 => a
  x%p64 => b
  call x%get_ptr(1, g32)
  call x%get_ptr(1, g64)
  print *, g32, g64, associated(g32, a), associated(g64, b)
  call take(h32)
  call take(h64)
  call take(v)
  print *, h32, h64, v, associated(h32, a), associated(v, arr)
end program
