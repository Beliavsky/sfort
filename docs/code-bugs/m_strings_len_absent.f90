! M_strings (commit 928e157), src/M_strings.F90, in notabs: lenout=len(outstr)
! with the OPTIONAL argument outstr absent (demo_notabs calls
! notabs(string,lgth=iout)). An absent argument may only be passed to PRESENT
! or to an OPTIONAL dummy; LEN of an assumed-length one is not a constant.
program m_strings_len_absent
  implicit none
  call s()
contains
  subroutine s(o)
    character(len=*), intent(out), optional :: o
    print *, len(o)
  end subroutine
end program
