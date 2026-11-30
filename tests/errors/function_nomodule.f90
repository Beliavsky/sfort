program p
    use mm
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_nomodule.f90:2:5: error: module "mm" is not defined; a module must come before its use
