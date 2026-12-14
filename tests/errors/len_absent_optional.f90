! LEN of an absent OPTIONAL argument (F2018 15.5.2.12), after a call that
! gave one: not the earlier argument's length.
program p
  implicit none
  character(len=7) :: w
  call s(w)
  call s()
contains
  subroutine s(c)
    character(len=*), intent(out), optional :: c
    if (present(c)) c = 'x'
    print *, len(c)
  end subroutine
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: len_absent_optional.f90:12:14: error: OPTIONAL argument "c" is not present
