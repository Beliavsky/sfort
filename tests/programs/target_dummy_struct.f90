! A scalar TARGET dummy of derived type: pointers to its components of
! intrinsic type point to the actual's, also after the call. Actuals are
! variables, array elements, elements of ALLOCATABLE array components,
! objects allocated through pointers (whose heap then grows) and
! structure constructors.
module mts
  implicit none
  type :: pt
    integer :: n = 0
    real :: x = 0.0
    character(3) :: tag = 'abc'
    integer :: v(2) = [1, 2]
  end type
  type :: box
    type(pt), allocatable :: items(:)
  end type
  type :: node
    integer :: val = 0
    type(node), pointer :: next => null()
  end type
  integer, pointer :: kn => null()
  real, pointer :: kx => null()
  character(3), pointer :: kt => null()
contains
  subroutine keep(p)
    type(pt), target :: p
    kn => p%n
    kx => p%x
    kt => p%tag
    p%n = p%n + 1
  end subroutine
  subroutine keepn(q)
    type(node), target :: q
    kn => q%val
  end subroutine
  integer function peek(p) result(r)
    type(pt), target, intent(in) :: p
    integer, pointer :: ip
    ip => p%n
    r = ip
  end function
  subroutine grow(k)
    integer, intent(in) :: k
    type(node), pointer :: z
    integer :: i
    do i = 1, k
      allocate (z)
    end do
  end subroutine
end module
program ts
  use mts
  implicit none
  type(pt), target :: a, arr(3)
  type(box), target :: b
  type(node), pointer :: h
  call keep(a)
  kn = 50; kx = 2.5; kt = 'xyz'
  print *, a%n, a%x, a%tag, a%v
  call keep(arr(2))
  kn = kn * 2
  print *, arr%n
  allocate (b%items(2))
  call keep(b%items(2))
  kn = 7
  print *, b%items%n, b%items(2)%tag
  allocate (h)
  h%val = 3
  call keepn(h)
  call grow(500)
  kn = kn + 1
  print *, h%val
  print *, peek(a), peek(pt(9, 1.0, 'q', [0, 0]))
end program
