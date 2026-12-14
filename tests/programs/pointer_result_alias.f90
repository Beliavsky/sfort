! A POINTER function result that points to the function's TARGET argument
! aliases the actual argument (as M_flatten's flatten does): changes through
! the result reach it, whether it is a whole array, a contiguous section, or
! a scalar for an assumed-rank dummy (through C_LOC and C_F_POINTER). A
! reference to such a function is a variable (F2008): it can be assigned
! to, passed to an INTENT(OUT) dummy, and given to ASSOCIATED.
module pointer_result_alias_m
  use, intrinsic :: iso_c_binding, only: c_loc, c_f_pointer
  implicit none
  integer, target :: store(0:4) = [10, 11, 12, 13, 14]
contains
  function whole(a) result(p)
    integer, target, intent(in) :: a(:)
    integer, pointer :: p(:)
    p => a
  end function whole

  function flat2(a) result(p)
    integer, target, contiguous, intent(in) :: a(:, :)
    integer, pointer :: p(:)
    p(1:size(a)) => a
  end function flat2

  function flat(a) result(p)
    integer, target, contiguous :: a(..)
    integer, pointer :: p(:)
    select rank (a)
    rank (0); call c_f_pointer(c_loc(a), p, [1])
    rank (1); p(1:size(a)) => a
    rank (2); p(1:size(a)) => a
    end select
  end function flat

  function shifted() result(p)
    integer, pointer :: p(:)
    p(0:) => store
  end function shifted

  function fresh(n) result(p)
    integer, intent(in) :: n
    integer, pointer :: p(:)
    integer :: i
    allocate (p(n))
    p = [(i*i, i = 1, n)]
  end function fresh

  recursive function tail(a, k) result(p)
    integer, target, intent(in) :: a(:)
    integer, intent(in) :: k
    integer, pointer :: p(:)
    if (k <= 1) then
      p => a
    else
      p => tail(a(2:), k - 1)
    end if
  end function tail

  function none() result(p)
    real, pointer :: p(:)
    p => null()
  end function none

  subroutine count_into(a, b)
    integer, intent(inout) :: a
    integer, intent(out) :: b(:)
    integer :: i
    do i = 1, size(b)
      a = a + 1
      b(i) = a
    end do
  end subroutine count_into

  subroutine double_target(a)
    integer, target, intent(inout) :: a(:)
    a = 2*a
  end subroutine double_target
end module pointer_result_alias_m

program pointer_result_alias
  use pointer_result_alias_m
  implicit none
  integer, target :: b0, b1(3), b2(2, 2), v(6)
  integer, pointer :: q(:)
  integer :: n, x(3)
  b0 = 0; b1 = 0; b2 = 0
  v = [1, 2, 3, 4, 5, 6]
  q => whole(b1)
  q(2) = 5
  print *, b1
  q => flat2(b2)
  q(3) = 7
  print *, b2
  q => flat(b2)
  q(4) = 9
  print *, b2
  q => flat(b0)
  q(1) = 3
  print *, b0
  whole(b1) = 4
  print *, b1
  n = 0
  call count_into(n, flat(b0))
  call count_into(n, flat(b2))
  print *, n, b0, b2
  q => whole(v(2:4))
  q(1) = -2
  print *, v
  q => shifted()
  print *, lbound(q), ubound(q), q(0)
  q(1) = 99
  print *, store
  x = fresh(3)
  print *, x, sum(fresh(4)), size(fresh(2))
  q => tail(v, 3)
  q(1) = -3
  print *, q, v
  print *, associated(none()), associated(whole(b1))
  print *, shifted() + 1
  ! (A section with a stride is copied to the TARGET dummy, and back.)
  call double_target(v(1:5:2))
  call double_target(v(5:6))
  print *, v
end program pointer_result_alias
