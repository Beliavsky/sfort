! gfortran's extension subroutine SYSTEM(COMMAND [, STATUS]).
program s
integer :: st
call system("echo hello from system")
call system("exit 3", st)
print *, st
call system("echo again", status=st)
print *, st
end program s
