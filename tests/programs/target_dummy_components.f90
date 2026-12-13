! Scalar TARGET dummies (see target_dummy) given components and component
! elements of structures, CHARACTER array elements, and ALLOCATABLE scalars.
module m5
  implicit none
  type :: pt
    integer :: n = 1
    integer :: v(3) = [1, 2, 3]
    character(4) :: s = 'abcd'
  end type
contains
  subroutine inc(x)
    integer, target :: x
    x = x + 10
  end subroutine
  subroutine up(c)
    character(*), target :: c
    c = 'ZZ'
  end subroutine
end module
program t5
  use m5
  implicit none
  type(pt), target :: p, q(2)
  character(6), target :: w = 'abcdef', ws(2) = ['uvwxyz', 'ghijkl']
  character(:), allocatable, target :: d
  integer, allocatable, target :: ia
  call inc(p%n)
  call inc(p%v(2))
  call inc(q(2)%n)
  call inc(q(1)%v(3))
  call up(p%s)
  call up(ws(2))
  d = 'hello'
  call up(d)
  allocate (ia)
  ia = 1
  call inc(ia)
  print *, p%n, p%v, q(2)%n, q(1)%v
  print *, p%s, ' ', q(2)%s, ' ', w, ' ', ws, ' ', d, ia
end program
