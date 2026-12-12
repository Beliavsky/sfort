! Substrings of array sections, a(sec)(i:j): in output lists (as M_sort's
! demo_unique prints them), in expressions and as actual arguments, and as
! the target of an assignment, from a scalar or an array (evaluated first,
! so overlapping elements are not seen half changed).
program substring_of_section
  implicit none
  character(len=:), allocatable :: s(:)
  character(len=6) :: t(3) = ['abcdef', 'ghijkl', 'mnopqr']
  character(len=4) :: m(2, 2) = reshape(['aaaa', 'bbbb', 'cccc', 'dddd'], [2, 2])
  character(len=3) :: u(3)
  integer :: n, i
  s = [character(len=8) :: 'orange', 'green', 'red']
  n = 3
  write (*, '(*(a,1x))') s(:)(:n)
  write (*, '(*(a,1x))') t(:)(2:4)
  write (*, '(*(a,1x))') s(1:2)(:n)
  print *, t(2:)(n:n+1)
  u = t(:)(4:6)
  print *, u
  print *, t(:)(1:1) // '-' // t(:)(6:6)
  print *, t(:)(1:2) == ['ab', 'xx', 'mn']
  print *, len(t(:)(2:3)), size(t(1:2)(1:1))
  print *, (adjustl(t(i:i+1)(5:6)), i = 1, 2)
  t(:)(2:3) = 'XY'
  print *, t
  t(2:3)(1:1) = t(1:2)(1:1)
  print *, t
  t(:)(5:) = ['11', '22', '33']
  print *, t
  m(1, :)(2:3) = ['pq', 'rs']
  print *, m
  m(:, 2)(4:4) = m(:, 1)(1:1)
  print *, m
  call show(t(:)(1:3))
contains
  subroutine show(x)
    character(len=*), intent(in) :: x(:)
    print *, size(x), len(x), x
  end subroutine
end program
