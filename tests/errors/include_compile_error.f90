! The message names the included file and its line.
program p
    implicit none
    include 'include_files/bad_statement.inc'
    print *, k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: include_files/bad_statement.inc:2:5: error: undeclared variable "undeclared_name"
