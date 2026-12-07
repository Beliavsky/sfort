program p
integer :: u
open (newunit=u, file='o.tmp', status='scratch', encoding='utf-8')
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_open_specs.f90:3:59: error: ENCODING= is not supported in OPEN yet
