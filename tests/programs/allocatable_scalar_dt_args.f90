! ALLOCATABLE scalar dummy arguments of derived type, TYPE and CLASS:
! INTENT(OUT) ones are finalized and deallocated on entry; OPTIONAL ones,
! components as actual arguments, functions, and MOVE_ALLOC of them.
module errs
  implicit none
  type :: error_type
    integer :: stat = 0
    character(len=:), allocatable :: message
  contains
    final :: escalate
  end type
  type :: base
    integer :: k = 1
  end type
  type, extends(base) :: ext
    real :: w = 2.5
  end type
  type :: holder
    integer :: id = 0
    type(error_type), allocatable :: err
  end type
contains
  subroutine escalate(e)
    type(error_type), intent(inout) :: e
    print '(a,i0)', 'finalizing stat=', e%stat
  end subroutine
  subroutine check(error, ok, msg)
    type(error_type), allocatable, intent(out) :: error
    logical, intent(in) :: ok
    character(*), intent(in), optional :: msg
    if (ok) return
    allocate(error)
    error%stat = 1
    if (present(msg)) then
      error%message = msg
    else
      error%message = 'failed'
    end if
  end subroutine
  subroutine test_a(error)
    type(error_type), allocatable, intent(out) :: error
    call check(error, 1 + 1 == 2)
    if (allocated(error)) return
    call check(error, 2 > 3, 'two is not above three')
  end subroutine
  subroutine maybe(error)
    type(error_type), allocatable, intent(out), optional :: error
    if (present(error)) then
      allocate(error)
      error%stat = 7
      error%message = 'optional'
    end if
  end subroutine
  subroutine make(b, which)
    class(base), allocatable, intent(out) :: b
    integer, intent(in) :: which
    if (which == 1) then
      allocate(base :: b)
    else
      allocate(ext :: b)
      b%k = 9
    end if
  end subroutine
  subroutine describe(b)
    class(base), allocatable, intent(in) :: b
    if (.not. allocated(b)) then
      print *, 'unallocated'
      return
    end if
    select type (b)
    type is (ext)
      print *, 'ext', b%k, b%w
    class default
      print *, 'base', b%k
    end select
  end subroutine
  logical function has(error)
    type(error_type), allocatable, intent(in) :: error
    has = allocated(error)
  end function
  subroutine bump(a)
    type(error_type), allocatable, intent(inout) :: a
    if (.not. allocated(a)) then
      allocate(a)
      a%stat = 10
    end if
    a%stat = a%stat + 1
  end subroutine
  subroutine take(from, to)
    type(error_type), allocatable, intent(inout) :: from, to
    call move_alloc(from, to)
  end subroutine
end module
program p
  use errs
  implicit none
  type(error_type), allocatable :: e, e2
  class(base), allocatable :: b
  type(holder) :: h
  call test_a(e)
  print *, allocated(e), has(e)
  if (allocated(e)) print '(i0,1x,a)', e%stat, e%message
  call maybe(e2)
  print '(i0,1x,a)', e2%stat, e2%message
  call maybe()
  call take(e2, e)
  print *, allocated(e2), allocated(e), e%message
  call describe(b)
  call make(b, 1)
  call describe(b)
  call make(b, 2)
  call describe(b)
  call check(h%err, .false., 'in a component')
  print *, allocated(h%err), h%err%message
  call check(h%err, .true.)
  print *, allocated(h%err)
  call basic()
contains
  subroutine basic()
    type(error_type), allocatable :: a, b
    call bump(a)
    call bump(a)
    print *, a%stat
    allocate(b)
    b%stat = 40
    call move_alloc(b, a)
    print *, allocated(a), allocated(b), a%stat
    deallocate(a)
    call bump(a)
    print *, a%stat
  end subroutine
end program
