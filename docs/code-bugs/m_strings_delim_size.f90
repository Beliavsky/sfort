! M_strings (commit 928e157), example/demo_delim.f90:52: call delim(line,
! ["#N#"],n,...) passes an array of 1 element for the explicit-shape dummy
! array(n), with n = 80. A dummy array must not have more elements than its
! actual argument (F2018 15.5.2.11). delim only looks at array(1) when it
! is '#N#', so compilers that do not check run it as intended.
program m_strings_delim_size
  implicit none
  call s(["#N#"], 80)
contains
  subroutine s(array, n)
    integer, intent(in) :: n
    character(len=*) :: array(n)
    print *, array(1)
  end subroutine
end program
