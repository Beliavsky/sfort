! The declared length of a CHARACTER array function result: its elements
! have it after ALLOCATE without a type-spec (TRANSFER to it, with it as the
! MOLD, needs it, as M_sort's anything_to_bytes does), and an
! explicit-shape result has it too.
program char_array_result_length
  implicit none
  character(len=1), allocatable :: r(:)
  integer :: n1, n2
  r = f(n1, n2)
  print *, n1, n2, len(r), size(r)
  print *, g(), len(g()), h(2), len(h(2))
contains
  function f(n1, n2) result(chars)
    integer, intent(out) :: n1, n2
    character(len=1), allocatable :: chars(:)
    allocate (chars(3))
    n1 = len(chars)
    chars = transfer(1, chars)
    n2 = size(chars)
  end function
  function g() result(r)
    character(len=3) :: r(2)
    r = ['ab', 'cd']
  end function
  function h(n) result(r)
    integer, intent(in) :: n
    character(len=n+1), allocatable :: r(:)
    allocate (r(n))
    r = 'xyzw'
  end function
end program
