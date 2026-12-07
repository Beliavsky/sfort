module m
end module m
submodule (m:missing) impl
end submodule impl
program p
print *, 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: submodule_no_parent.f90:3:1: error: the parent submodule "missing" of submodule "impl" is not in the program
