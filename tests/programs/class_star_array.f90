! CLASS(*) array dummies: SIZE, SELECT TYPE on the array (the associate name
! is the actual argument's storage, so INTENT(OUT) values reach it),
! elements passed to CLASS(*) scalar dummies (and copied back, as M_sort's
! swap_any does), and a CLASS(*) array passed on.
module class_star_array_m
  implicit none
contains
  function describe(x) result(s)
    class(*), intent(in) :: x
    character(len=:), allocatable :: s
    character(len=40) :: buf
    select type (x)
    type is (integer); write (buf, '(i0)') x
    type is (real); write (buf, '(f0.2)') x
    type is (double precision); write (buf, '(f0.4)') x
    type is (character(len=*)); buf = '"'//x//'"'
    type is (logical); write (buf, '(l1)') x
    class default; buf = '?'
    end select
    s = trim(buf)
  end function
  function describe_all(v) result(s)
    class(*), intent(in) :: v(:)
    character(len=:), allocatable :: s
    integer :: i
    s = ''
    do i = 1, size(v)
      s = s//describe(v(i))//' '
    end do
  end function
  subroutine count_type(v)
    class(*), intent(in) :: v(:)
    select type (v)
    type is (integer); print *, 'integer array', size(v), sum(v)
    type is (real); print *, 'real array', size(v), maxval(v)
    type is (character(len=*)); print *, 'character array', len(v), v
    class default; print *, 'other', size(v)
    end select
  end subroutine
  subroutine fill(values, n)
    class(*), intent(out) :: values(:)
    integer, intent(out) :: n
    integer :: i
    n = 0
    select type (values)
    type is (integer)
      do i = 1, size(values)
        values(i) = 10*i
      end do
      n = size(values)
    type is (real)
      values = -1.5
      n = -size(values)
    end select
  end subroutine
  subroutine swap_scalar(a, b)
    class(*) :: a, b
    select type (a)
    type is (integer)
      select type (b)
      type is (integer)
        call swap_i(a, b)
      end select
    type is (character(len=*))
      select type (b)
      type is (character(len=*))
        call swap_c(a, b)
      end select
    end select
  end subroutine
  subroutine swap_i(a, b)
    integer :: a, b, t
    t = a; a = b; b = t
  end subroutine
  subroutine swap_c(a, b)
    character(len=*) :: a, b
    character(len=len(a)) :: t
    t = a; a = b; b = t
  end subroutine
  subroutine swap_array(a, b)
    class(*) :: a(:), b(:)
    integer :: i
    do i = 1, size(a)
      call swap_scalar(a(i), b(i))
    end do
  end subroutine
  subroutine pass_on(v)
    class(*), intent(in) :: v(:)
    call count_type(v)
  end subroutine
end module

program class_star_array
  use class_star_array_m
  implicit none
  integer :: iv(3) = [1, 2, 3], jv(3) = [7, 8, 9], n
  real :: rv(2) = [1.25, 2.5]
  character(len=3) :: cv(2) = ['ab ', 'cde'], dv(2) = ['xyz', 'uvw']
  logical :: lv(2) = [.true., .false.]
  double precision :: dpv(1) = [3.14159d0]
  print '(a)', describe_all(iv)
  print '(a)', describe_all(rv)
  print '(a)', describe_all(cv)
  print '(a)', describe_all(lv)
  print '(a)', describe_all(dpv)
  print '(a)', describe_all([4, 5])
  call count_type(iv); call count_type(rv); call count_type(cv); call count_type(lv)
  call pass_on(iv(2:3))
  call fill(iv, n); print *, iv, n
  call fill(rv, n); print *, rv, n
  call swap_array(iv, jv); print *, iv, jv
  call swap_array(cv, dv); print *, cv, ' ', dv
end program
