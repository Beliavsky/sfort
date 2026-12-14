! A CLASS(t) INTENT(OUT) dummy (as MAC's specify and construct have): the
! procedure defines the actual's object, whose ALLOCATABLE components are
! deallocated on entry and whose components with default values take them;
! the actual need not be defined. A generic binding called with a
! component of a CLASS dummy as an argument, self%ctype.
module class_intent_out_m
  implicit none
  type :: spec
    integer, allocatable :: dims(:)
    integer :: lyt = 0
    integer :: n
  contains
    procedure, pass(self) :: specify
  end type spec
  type, extends(spec) :: cont
    real, allocatable :: r(:)
  end type cont
  type :: box
    private
    integer :: ctype = 0
    integer, allocatable, public :: st(:)
  contains
    private
    procedure, pass(self) :: build_c, build_i
    generic, public :: build => build_c, build_i
    procedure, pass(self), public :: half
  end type box
contains
  subroutine specify(self, d)
    class(spec), intent(out) :: self
    integer, intent(in) :: d(:)
    allocate (self%dims(size(d)))
    self%dims = d
    self%lyt = self%lyt + 1
    self%n = size(d)
  end subroutine specify

  subroutine set_n(self, k)
    class(spec), intent(out) :: self
    integer, intent(in) :: k
    self%n = k
  end subroutine set_n

  subroutine build_c(self, ctype, n)
    class(box), intent(out) :: self
    character(len=*), intent(in) :: ctype
    integer, intent(in) :: n
    self%ctype = len(ctype)
    allocate (self%st(n))
    self%st = 1
  end subroutine build_c

  subroutine build_i(self, ctype, n)
    class(box), intent(out) :: self
    integer, intent(in) :: ctype
    integer, intent(in) :: n
    self%ctype = ctype
    allocate (self%st(n))
    self%st = ctype
  end subroutine build_i

  function half(self) result(r)
    class(box), intent(inout) :: self
    type(box) :: r
    call r%build(self%ctype, size(self%st)/2)
  end function half
end module class_intent_out_m

program class_intent_out
  use class_intent_out_m
  implicit none
  type(spec) :: a, u
  type(cont) :: c
  type(box) :: b, h
  call a%specify([2, 3, 4])
  call a%specify([5, 6])
  print *, a%dims, a%lyt, a%n
  call c%specify([1])
  call c%specify([7, 8])
  print *, c%dims, c%lyt, c%n
  call set_n(u, 9)
  print *, u%n, u%lyt
  call b%build(5, 6)
  h = b%half()
  print *, h%st
  call b%build('ab', 2)
  print *, b%st
end program class_intent_out
