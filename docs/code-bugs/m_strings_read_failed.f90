! M_strings (commit 928e157), src/M_strings.F90:7382, in a2d: a string
! such as 'oFF' is read with an O edit descriptor, which fails (IERR is set),
! and the variable read, left undefined, is used anyway.
program m_strings_read_failed
  implicit none
  character(len=10) :: chars = 'FF'
  integer :: intg, ierr
  real(kind=8) :: valu
  read (chars, '(O10)', iostat=ierr) intg
  valu = dble(intg)
  print *, ierr /= 0, valu
end program
