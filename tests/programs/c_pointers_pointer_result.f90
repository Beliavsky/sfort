! C_F_POINTER and bounds remapping (p(1:n) => a, a whole array of any rank)
! giving the POINTER array result of a function; a generic with an
! assumed-rank dummy given a scalar, which need not be defined.
module c_pointers_pointer_result_m
  use, intrinsic :: iso_c_binding, only: c_loc, c_f_pointer
  implicit none
  interface flat
    module procedure flat_int, flat_real
  end interface
contains
  function flat_int(a) result(p)
    integer, target, contiguous :: a(..)
    integer, pointer :: p(:)
    integer :: n
    n = size(a)
    select rank (a)
    rank (0)
      call c_f_pointer(c_loc(a), p, [1])
    rank (1)
      p(1:n) => a
    rank (2)
      p(1:n) => a
    rank (3)
      p(1:n) => a
    rank default
      p => null()
    end select
  end function
  function flat_real(a) result(p)
    real, target, contiguous :: a(..)
    real, pointer :: p(:)
    integer :: n
    n = size(a)
    select rank (a)
    rank (2)
      p(1:n) => a
    rank default
      p => null()
    end select
  end function
  integer function count_of(a)
    integer, target, contiguous :: a(..)
    count_of = size(a)
  end function
end module
program c_pointers_pointer_result
  use c_pointers_pointer_result_m
  implicit none
  integer, target :: b0, b1(-1:1), b2(2, 2), b3(2, 2, 1), unset
  real, target :: r2(2, 3)
  integer, pointer, contiguous :: whole(:, :)
  integer, pointer :: line(:)
  integer :: i
  b0 = 7
  b1 = [1, 2, 3]
  b2 = reshape([4, 5, 6, 7], [2, 2])
  b3 = reshape([8, 9, 10, 11], [2, 2, 1])
  r2 = reshape([(real(i), i = 1, 6)], [2, 3])
  print *, flat(b0)
  print *, flat(b1)
  print *, flat(b2)
  print *, flat(b3)
  print *, flat(r2), size(flat(r2))
  print *, count_of(unset), count_of(b3)
  whole => b2
  line(0:3) => whole
  line(3) = 70
  print *, b2, lbound(line), ubound(line)
  line(1:2) => b3
  print *, line
end program
