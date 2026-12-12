! TYPE(intrinsic-type-spec) (F2008) in declarations, as M_sort's
! type(real(kind=real32)) :: x, y.
program type_intrinsic_spec
  use iso_fortran_env, only: real32, int8
  implicit none
  type(real(kind=real32)) :: x, y
  type(integer(int8)) :: b(2)
  type(character(len=5)) :: s
  type(double precision) :: d
  type(logical) :: l
  type(complex(8)) :: z
  type(integer) :: n
  x = 1.5; y = 2.5; b = [3_int8, 4_int8]; s = 'abcdefg'; d = 1d0/3; l = .true.; z = (1d0, 2d0); n = 7
  call swap(x, y)
  print *, x, y, b, kind(b), s, d, l, z, n
contains
  elemental subroutine swap(p, q)
    type(real(kind=real32)), intent(inout) :: p, q
    type(real(kind=real32)) :: t
    t = p; p = q; q = t
  end subroutine
end program
