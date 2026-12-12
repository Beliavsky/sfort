! CLASS(*) array dummies as M_strings uses them: a generic with scalar and
! array CLASS(*) specifics, OPTIONAL arrays, internal READ into elements of
! a SELECT TYPE name, rank 2, and INTEGER and REAL kinds in the guards.
module class_star_array_generic_m
  use iso_fortran_env, only: int8, int16, int32, int64, real32, real64
  implicit none
  interface str
    module procedure str_scalar, str_vector
  end interface
contains
  function str_scalar(x) result(s)
    class(*), intent(in) :: x
    character(len=:), allocatable :: s
    character(len=64) :: b
    select type (x)
    type is (integer(int8)); write (b, '(i0)') x
    type is (integer(int16)); write (b, '(i0)') x
    type is (integer(int32)); write (b, '(i0)') x
    type is (integer(int64)); write (b, '(i0)') x
    type is (real(real32)); write (b, '(g0)') x
    type is (real(real64)); write (b, '(g0)') x
    type is (complex); write (b, '("(",g0,",",g0,")")') x
    type is (character(len=*)); b = x
    type is (logical); write (b, '(l1)') x
    class default; b = '?'
    end select
    s = trim(b)
  end function
  function str_vector(x) result(s)
    class(*), intent(in) :: x(:)
    character(len=:), allocatable :: s
    integer :: i
    s = '['
    do i = 1, size(x)
      s = s//str_scalar(x(i))
      if (i < size(x)) s = s//','
    end do
    s = s//']'
  end function
  function join(g1, g2, g3) result(s)
    class(*), intent(in) :: g1(:)
    class(*), intent(in), optional :: g2(:), g3(:)
    character(len=:), allocatable :: s
    s = str(g1)
    if (present(g2)) s = s//' '//str(g2)
    if (present(g3)) s = s//' '//str(g3)
  end function
  subroutine read_values(line, values, icount)
    character(len=*), intent(in) :: line
    class(*), intent(out) :: values(:)
    integer, intent(out) :: icount
    character(len=len(line)) :: words(size(values))
    integer :: i, ios
    words = ' '
    read (line, *, iostat=ios) words
    icount = 0
    do i = 1, size(values)
      if (words(i) == ' ') cycle
      select type (values)
      type is (integer); read (words(i), *, iostat=ios) values(icount + 1)
      type is (real); read (words(i), *, iostat=ios) values(icount + 1)
      type is (character(len=*)); values(icount + 1) = words(i)
      end select
      if (ios == 0) icount = icount + 1
    end do
  end subroutine
  subroutine shape_of(m)
    class(*), intent(in) :: m(:, :)
    select type (m)
    type is (integer); print *, shape(m), m(2, 1), sum(m, dim=1)
    class default; print *, 'not integer', shape(m)
    end select
  end subroutine
end module

program class_star_array_generic
  use class_star_array_generic_m
  implicit none
  integer :: iv(4), n, m(2, 3)
  real :: rv(3)
  character(len=8) :: cv(3)
  print '(a)', str(5), ' ', str([1_int8, -2_int8]), ' ', str([1000_int16]), ' ', str([2_int64**40])
  print '(a)', str([(1.0, 2.0)]), ' ', str(['ab', 'cd']), ' ', str([.true.]), ' ', str(2.5d0)
  print '(a)', join([1, 2]), ' | ', join([1, 2], ['x']), ' | ', join([1, 2], g3=[3.5])
  call read_values('10 20 abc 40', iv, n); print *, n, iv(1:n)
  call read_values('1.5 2.5', rv(1:2), n); print *, n, rv(1:n)
  call read_values('hello there you', cv, n); print *, n, cv
  m = reshape([1, 2, 3, 4, 5, 6], [2, 3])
  call shape_of(m)
  call shape_of(real(m))
end program
