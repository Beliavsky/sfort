program p
    implicit none
    logical :: f
    f = .true.
    select case (f)
    case (.false.:.true.)
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_logical_range.f90:6:11: error: a LOGICAL CASE value cannot be a range
