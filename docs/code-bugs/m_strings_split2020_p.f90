! M_strings (commit 928e157), example/demo_split2020.f90:60: the STEP form
! loop tests p before anything has given it a value (p = 0 was meant).
program m_strings_split2020_p
  implicit none
  character(len=:), allocatable :: string
  integer :: p
  string = " one,   last  example  "
  do while (p < len(string))
    p = p + 1
  end do
  print *, p
end program
