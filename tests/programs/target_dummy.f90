! Scalar TARGET dummies of intrinsic type are associated with their actual
! arguments (F2018 15.5.2.4): a pointer to the dummy points to the actual,
! also after the call; ASSOCIATED(p, dummy); changes through the dummy reach
! the actual at once. Actuals are variables, array elements, pointers,
! INTENT(IN) dummies, DO variables and expressions; dummies are OPTIONAL,
! CHARACTER(*), INTENT(IN) and without INTENT.
module m
  implicit none
  integer, pointer :: gp => null()
  real, pointer :: rp => null()
  character(:), pointer :: cp => null()
contains
  subroutine keep(x)
    integer, target, intent(inout) :: x
    gp => x
    x = x + 1
  end subroutine
  subroutine keepr(r, n)
    real, target :: r
    integer, intent(in) :: n
    rp => r
    r = r * n
  end subroutine
  subroutine keepc(c)
    character(*), target :: c
    cp => c
  end subroutine
  logical function same(x, y)
    integer, target, intent(in) :: x
    integer, pointer, intent(in) :: y
    same = associated(y, x)
  end function
  integer function twice(x)
    integer, target, intent(in) :: x
    integer, pointer :: q
    q => x
    twice = 2*q
  end function
  subroutine opt(x)
    integer, target, optional :: x
    if (present(x)) then
      gp => x
    else
      print *, 'absent'
    end if
  end subroutine
end module
program t1
  use m
  implicit none
  integer, target :: a = 5, arr(3) = [1, 2, 3]
  integer, pointer :: p
  real, target :: s = 1.5
  character(5), target :: w = 'hello'
  call keep(a)
  print *, a, gp, associated(gp, a)
  gp = 40
  print *, a
  call keep(arr(2))
  gp = gp * 10
  print *, arr, associated(gp, arr(2))
  call keepr(s, 3)
  print *, s, rp, associated(rp, s)
  call keepc(w)
  cp(1:1) = 'J'
  print *, w, len(cp)
  p => a
  print *, same(a, p), same(arr(1), p)
  print *, twice(a), twice(7), twice(arr(3) + 1)
  call opt()
  call opt(arr(3))
  gp = -1
  print *, arr
  p => arr(1)
  call keep(p)
  print *, arr, associated(gp, arr(1))
end program
