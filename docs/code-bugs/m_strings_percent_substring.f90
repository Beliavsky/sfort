! M_strings (commit 928e157), example/demo_percent_decode.f90:26: the loop
! do j=0,255; input(j:j)=char(j) stores char(0) into input(0:0), before the
! start of the string (input(j+1:j+1) was meant). A substring must lie within
! its string (F2018 9.4.1). The expected encoding in the demo starts at %01
! and ends with %20, the blank never overwritten, matching what the bug does.
program m_strings_percent_substring
  implicit none
  character(len=:), allocatable :: input
  integer :: j
  input = repeat(' ', 4)
  do j = 0, 3
    input(j:j) = char(65 + j)
  end do
  print *, input
end program
