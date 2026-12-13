! A TARGET dummy of derived type with CLASS(*), POINTER and ALLOCATABLE
! components (which are still passed as copies, in and back).
module mts2
  implicit none
  type :: key_t
    integer :: k = 0
  end type
  type :: item
    class(*), allocatable :: val
    class(*), pointer :: ref => null()
    type(item), pointer :: next => null()
    type(key_t), allocatable :: key
    class(key_t), allocatable :: ckey
  end type
contains
  subroutine show(it)
    type(item), target, intent(in) :: it
    select type (v => it%val)
    type is (integer)
      print *, 'int', v
    type is (character(*))
      print *, 'str ', v
    end select
    print *, associated(it%ref), associated(it%next), allocated(it%key), allocated(it%ckey)
    if (allocated(it%key)) print *, it%key%k
    if (allocated(it%ckey)) print *, it%ckey%k
  end subroutine
  subroutine change(it)
    type(item), target :: it
    it%val = 'changed'
    allocate (it%next)
    it%next%val = 99
    it%key = key_t(5)
    it%ckey = key_t(6)
  end subroutine
end module
program ts2
  use mts2
  implicit none
  type(item), target :: a, arr(2)
  type(item), pointer :: p
  integer, target :: t = 3
  a%val = 42
  call show(a)
  call change(a)
  call show(a)
  call show(a%next)
  allocate (p)
  p%val = 7
  allocate (p%ref, source=t)
  call change(p)
  call show(p)
  call change(arr(2))
  call show(arr(2))
end program
