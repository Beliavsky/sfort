! Scalar TARGET dummies (see target_dummy): passed on to other dummies, used
! by internal procedures and recursion; COMPLEX, LOGICAL and INTENT(OUT)
! CHARACTER(*) ones.
module m2
  implicit none
  integer, pointer :: gp => null()
contains
  subroutine inner_keep(y)
    integer, target, intent(in) :: y
    gp => y
  end subroutine
  subroutine outer(x)
    integer, target, intent(in) :: x
    call inner_keep(x)
    print *, associated(gp, x)
  end subroutine
  subroutine bump(z)
    integer, intent(inout) :: z
    z = z + 100
  end subroutine
  subroutine via(x)
    integer, target :: x
    integer :: v(2)
    call bump(x)
    v = [x, x + 1]
    print *, v
    write (*, '(i0)') x
    call host()
    x = x + 0
  contains
    subroutine host()
      x = x * 2
    end subroutine
  end subroutine
  recursive subroutine rec(x, n)
    integer, target :: x
    integer, intent(in) :: n
    if (n > 0) then
      x = x + n
      call rec(x, n - 1)
    end if
  end subroutine
  subroutine setc(c)
    character(*), target, intent(out) :: c
    c = 'xyz'
  end subroutine
  subroutine cplx(z, l)
    complex, target :: z
    logical, target :: l
    complex, pointer :: pz
    pz => z
    pz = pz * (0.0, 1.0)
    l = .not. l
  end subroutine
end module
program t2
  use m2
  implicit none
  integer, target :: a(4) = [10, 20, 30, 40], b, k, i
  character(6), target :: s
  complex, target :: z = (1.0, 2.0)
  logical :: l = .true.
  call outer(a(3))
  print *, associated(gp, a(3))
  b = 1
  call via(b)
  print *, b
  call rec(a(1), 3)
  print *, a
  call setc(s)
  print *, '[', s, ']'
  call cplx(z, l)
  print *, z, l
  k = 4
  call rec(k, 2)
  print *, k
  do i = 1, 2
    call outer(i)
  end do
end program
