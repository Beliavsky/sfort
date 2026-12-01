subroutine s()
end subroutine s
subroutine s()
end subroutine s
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ext_defined_twice.f90:3:1: error: external procedure "s" is defined twice
