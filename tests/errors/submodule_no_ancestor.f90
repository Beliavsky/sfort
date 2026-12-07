submodule (nowhere) impl
contains
end submodule impl
program p
print *, 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: submodule_no_ancestor.f90:1:1: error: the ancestor module "nowhere" of submodule "impl" is not in the program
