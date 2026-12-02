block data init
integer :: a
common /c/ a
data a /5/
end block data init
program p
integer :: a
common /c/ a
print *, a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_block_data.f90:1:1: error: BLOCK DATA is not supported
