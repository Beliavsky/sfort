! Another main program with its own copy of module working_kinds: --dep
! never takes modules from files with a main program.
module working_kinds
implicit none
integer, parameter :: wp = kind(1.0)
end module working_kinds
program other_program
use working_kinds
print *, wp
end program other_program
