! STOP and ERROR STOP with QUIET= (F2018): with QUIET=.true. nothing is
! written, but the exit status is kept (1 for ERROR STOP with a string code).
program stop_quiet
implicit none
logical :: quiet
quiet = len_trim('x') == 1
print *, 'before'
if (.not. quiet) stop 2, quiet=.false.
error stop 'not shown', quiet=quiet
end program stop_quiet
