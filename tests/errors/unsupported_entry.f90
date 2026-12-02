subroutine s(n)
integer :: n
print *, 's', n
return
entry t(n)
print *, 't', n
end subroutine s
program p
call s(1)
call t(2)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_entry.f90:5:1: error: ENTRY statements are not supported yet
