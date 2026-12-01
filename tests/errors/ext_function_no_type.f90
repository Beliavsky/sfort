integer function f()
    f = 1
end function f
program p
    implicit none
    print *, f()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ext_function_no_type.f90:6:14: error: external function "f" has no type here; declare it, as in integer(4) :: f, or give an interface block
