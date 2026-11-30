program logical_ops
  implicit none
  logical :: p, q
  integer :: i
  do i = 0, 3
     p = mod(i, 2) == 1
     q = i >= 2
     print *, p, q, p .and. q, p .or. q, .not. p, p .eqv. q, p .neqv. q
  end do
  p = .true.
  q = .not. p .or. p .and. .false.
  print *, q, .true. .eqv. .false. .eqv. .false.
end program logical_ops
