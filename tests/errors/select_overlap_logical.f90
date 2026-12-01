program p
    implicit none
    logical :: f
    f = .true.
    select case (f)
    case (.true.)
    case (.true.)
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_overlap_logical.f90:7:11: error: this CASE value overlaps an earlier one
