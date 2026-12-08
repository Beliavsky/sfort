! STOP with an INTEGER code and QUIET=.true.: the code is the exit status.
program stop_quiet_code
implicit none
print *, 'done'
stop 3, quiet=.true.
end program stop_quiet_code
