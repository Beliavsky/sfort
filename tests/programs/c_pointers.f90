module c_pointers_m
  use iso_c_binding
  implicit none
  type :: holder
    type(c_ptr) :: p = c_null_ptr
    integer :: n = 0
  end type
contains
  subroutine fill(p, n)
    type(c_ptr), intent(in) :: p
    integer, intent(in) :: n
    real(c_double), pointer :: a(:)
    integer :: i
    call c_f_pointer(p, a, [n])
    a = 2.0_c_double * [(real(i, c_double), i = 1, n)]
  end subroutine
  integer function twice(x) bind(c)
    integer(c_int), value :: x
    twice = 2*x
  end function
  subroutine bump(p)
    type(c_ptr), value :: p
    integer, pointer :: k
    call c_f_pointer(p, k)
    k = k + 1
  end subroutine
end module
program c_pointers
  use c_pointers_m
  implicit none
  abstract interface
    integer function iface(x) bind(c)
      import :: c_int
      integer(c_int), value :: x
    end function
  end interface
  real(c_double), target :: x(4) = 0
  integer, target :: m = 5, grid(2, 3)
  integer, pointer :: g(:, :), q(:)
  type(c_ptr) :: p1, p2
  type(c_funptr) :: fp
  procedure(iface), pointer :: f
  type(holder) :: h
  integer :: i
  call fill(c_loc(x), 4)
  print *, x
  call fill(c_loc(x(3)), 2)
  print *, x
  p1 = c_loc(m)
  call bump(p1)
  print *, m
  print *, c_associated(p1), c_associated(c_null_ptr), c_associated(p1, c_loc(m)), c_associated(p1, c_loc(x))
  print *, c_associated(h%p)
  h%p = c_loc(grid)
  grid = reshape([(i, i = 1, 6)], [2, 3])
  call c_f_pointer(h%p, g, [3, 2])
  print *, g(3, 1), g(1, 2), shape(g)
  call c_f_pointer(h%p, q, [6])
  q(6) = 60
  print *, grid(2, 3)
  p2 = c_null_ptr
  call c_f_pointer(p2, q, [1])
  print *, associated(q)
  fp = c_funloc(twice)
  call c_f_procpointer(fp, f)
  print *, f(21), c_associated(fp), c_associated(c_null_funptr)
end program
