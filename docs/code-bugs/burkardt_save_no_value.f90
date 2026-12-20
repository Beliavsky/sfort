! John Burkardt's newton_rc.f90:89: "integer, save :: ncall", counted with
! ncall = ncall + 1 but never given a first value (an initializer,
! "integer, save :: ncall = 0", was meant). A variable must be defined when
! it is referenced (F2018 19.6.6); SAVE keeps a value, it does not give one.
program burkardt_save_no_value
  implicit none
  call count_calls ( )
  call count_calls ( )
contains
  subroutine count_calls ( )
    integer, save :: ncall
    ncall = ncall + 1
    print *, ncall
  end subroutine count_calls
end program burkardt_save_no_value
