program control_if
  implicit none
  integer :: i, n
  logical :: big
  do i = -2, 12, 3
     if (i < 0) then
        print *, i, 'negative'
     else if (i == 0) then
        print *, i, 'zero'
     else if (i > 0 .and. i < 5) then
        print *, i, 'small'
     else
        print *, i, 'large'
     end if
  end do
  n = 7
  if (n > 5) print *, 'n > 5'
  if (n > 50) print *, 'never'
  big = n >= 7
  if (big) then
     if (mod(n, 2) == 1) then
        print *, 'odd and big'
     endif
  endif
  if (n .eq. 7 .and. .not. (n .ne. 7)) print *, 'dotted forms'
  if (n /= 7 .or. n <= 7) print *, 'or works'
end program control_if
