program p
    implicit none
    integer :: ios, m
    read (*, *, iostat=ios, iomsg=m) ios
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_iomsg_not_character.f90:4:35: error: IOMSG= needs a CHARACTER variable
