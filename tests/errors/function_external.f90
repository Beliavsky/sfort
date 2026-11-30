pure integer function f(x)
    integer, intent(in) :: x
    f = x
end function f
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_external.f90:1:1: error: procedures must be in a module, before the main program
