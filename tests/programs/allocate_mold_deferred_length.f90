! ALLOCATE (s, MOLD=t) of a deferred-length CHARACTER scalar gives s the
! length of t (as M_strings's nospace does); its value is then assigned.
program allocate_mold_deferred_length
  implicit none
  character(len=:), allocatable :: s
  character(len=7) :: t = 'abc def'
  allocate (s, mold=t)
  s(:) = 'x'
  print *, len(s), '[', s, ']'
  print *, '[', nospace(' a b  c '), ']'
contains
  function nospace(line)
    character(len=*), intent(in) :: line
    character(len=:), allocatable :: nospace
    integer :: i, ipos
    allocate (nospace, mold=line)
    nospace(:len_trim(nospace)) = ' '
    ipos = 0
    do i = 1, len_trim(line)
      if (line(i:i) == ' ') cycle
      ipos = ipos + 1
      nospace(ipos:ipos) = line(i:i)
    end do
    nospace = trim(nospace(:ipos))
  end function
end program
