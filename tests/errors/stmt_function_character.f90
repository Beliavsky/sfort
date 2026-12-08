program p
character(5) :: c
integer :: i
c(i) = "abcde"
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: stmt_function_character.f90:4:1: error: CHARACTER statement functions are not supported yet
