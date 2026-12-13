! CHARACTER arrays as internal files: each element is a record. A WRITE
! fills elements from the first (the rest keep their values); a READ reads
! them in order, also from sections. LEN of an element or a substring of an
! undefined variable, as the record length needs.
program internal_file_arrays
  implicit none
  character(len=8) :: a(3), b(2,2)
  character(len=:), allocatable :: d(:)
  character(len=6) :: s
  integer :: i, j, k, v(6)
  real :: x
  a = 'q'
  write (a, *) 'ab'
  print '(3("[",a,"]"))', a
  write (a, '(a)') 'ab', 'cd'
  print '(3("[",a,"]"))', a
  write (a, '(i3/i4/i5)') 1, 2, 3
  print '(3("[",a,"]"))', a
  write (b, '(a)') '11', '22', '33', '44'
  print '(4("[",a,"]"))', b
  allocate (character(len=4) :: d(2))
  write (d, '(2i2)') 1, 2, 3, 4
  print '(2("[",a,"]"))', d
  write (a(2), '(i8)') 12345678
  print '(3("[",a,"]"))', a
  write (s(2:4), '(i3)') 789
  print *, s(2:4), len(s(2:4)), len(s(5:)), len(a(3)(2:5))
  a = ['  1  2  ', '  3     ', '  4  5  ']
  read (a, *) i, j, k
  print *, i, j, k
  read (a, '(2i3)') v(1:6)
  print *, v
  read (a(2:3), *) i, j
  print *, i, j
  read (a(3:1:-1), '(i3)') i, j, k
  print *, i, j, k
  read (a, '(i3)', iostat=i) v(1:4)
  print *, i
  b = reshape(['1.5', '2.5', '3.5', '4.5'], [2, 2])
  read (b(2, :), *) x, x
  print *, x
  write (a, '(a/a)') f(3), f(4)
  print '(3("[",a,"]"))', a
  a = 'q'
  write (a, '(a/)') 'zz'
  print '(3("[",a,"]"))', a
contains
  function f(n) result(r)
    integer, intent(in) :: n
    character(len=5) :: r, w(2)
    write (w, '(i2)') n, n*n
    r = trim(w(1))//trim(w(2))
  end function f
end program internal_file_arrays
