real function kount()
    kount = 1.0
end function kount
program p
    print *, kount()
end program p
! SFORT-OPTIONS: --implicit-typing
! EXPECT-EXIT: 1
! EXPECT-STDERR: ext_implicit_mismatch.f90:5:14: error: external function "kount" returns REAL(4), but its implicit type here is INTEGER(4)
