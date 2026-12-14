module c_pointers_types_m
  use, intrinsic :: iso_c_binding, only: c_ptr, c_loc, c_f_pointer, c_associated, c_null_ptr, c_int, c_char
  implicit none
contains
  function where_is(x) result(p)
    integer(c_int), target, intent(in) :: x(:)
    type(c_ptr) :: p
    p = c_loc(x(2))
  end function
end module
program c_pointers_types
  use c_pointers_types_m
  implicit none
  integer(c_int), allocatable, target :: a(:)
  character(kind=c_char, len=5), target :: word = 'hello'
  character(kind=c_char, len=5), pointer :: w
  logical, target :: flag = .false.
  logical, pointer :: lf
  complex, target :: z = (1.0, 2.0)
  complex, pointer :: zp
  type(c_ptr) :: ps(3)
  integer(c_int), pointer :: v(:), s
  integer :: i
  allocate (a(5))
  a = [(10*i, i = 1, 5)]
  ps(1) = where_is(a)
  call c_f_pointer(ps(1), s)
  print *, s
  call c_f_pointer(cptr=c_loc(a), fptr=v, shape=[5])
  v(5) = -1
  print *, a(5), size(v), lbound(v)
  ps(2) = c_loc(word)
  call c_f_pointer(ps(2), w)
  w(1:1) = 'j'
  print *, word
  ps(3) = c_loc(flag)
  call c_f_pointer(ps(3), lf)
  lf = .true.
  print *, flag
  call c_f_pointer(c_loc(z), zp)
  zp = zp * 2
  print *, z
  print *, (c_associated(ps(i)), i = 1, 3), c_associated(ps(1), ps(2))
  ps = c_null_ptr
  print *, any([(c_associated(ps(i)), i = 1, 3)])
end program
