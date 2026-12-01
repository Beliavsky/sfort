program p
    implicit none
    character(len=3) :: s
    s = 'abc'
    select case (s)
    case ('a':'c')
    case ('b')
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_overlap_char.f90:7:11: error: this CASE value overlaps an earlier one
