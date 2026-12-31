! SFIX-OPTIONS: --intrinsic-keywords
! Arguments of intrinsics that name what they are (DIM, KIND, MASK, BACK,
! NCOPIES) given by position get their keywords: a MASK given second is
! told from a DIM by its type, an argument on a continuation line or in
! parentheses keeps its place, upper case stays upper case; a function of
! the program named like an intrinsic, an array, and arguments with
! keywords already are left as they are.
module stats
  implicit none
contains
  integer function count_odd(v, n)
    integer, intent(in) :: v(:), n
    count_odd = count(mod(v(1:n), 2) == 1, 1)
  end function count_odd
  ! (Not the intrinsic LEN_TRIM: its second argument is no kind.)
  integer function len_trim(s, k)
    character(*), intent(in) :: s
    integer, intent(in) :: k
    len_trim = len(s) * k
  end function len_trim
end module stats

program p
  use stats, only: count_odd, len_trim
  implicit none
  integer :: a(2, 3), i, size2(2)
  real :: x(4)
  logical :: m(4)
  character(len=8) :: s
  a = reshape([(i, i = 1, 6)], [2, 3])
  x = [3.0, -1.0, 4.0, -1.5]
  m = x > 0
  s = 'abcabc'
  size2 = [5, 6]
  print *, sum(a, 1), sum(x, m), maxval(x, 1, m), minloc(x, (m))
  PRINT *, SIZE(A, 2), INT(X(1), 8), INDEX(S, 'b', .TRUE.)
  print *, spread(x(1:2), 1, &
                  2)
  print *, size2(2), len_trim(s, 3), count_odd([1, 2, 3], 3)
  print *, sum(a, dim=2), maxloc(x, mask=m), real(a(1, 1), kind=8)
end program p
