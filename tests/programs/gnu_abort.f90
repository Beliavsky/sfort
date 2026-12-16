program gnu_abort
  ! gfortran's extension ABORT: C's abort, with its exit status.
  print *, 'before'
  call abort()
  print *, 'not reached'
end program gnu_abort
