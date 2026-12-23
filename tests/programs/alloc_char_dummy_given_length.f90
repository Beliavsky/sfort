! ALLOCATABLE CHARACTER scalar dummies of assumed length, CHARACTER(*), and of
! a constant length: an actual argument of that length, kept on ALLOCATE (only
! CHARACTER(:) is deferred). Fujitsu suite 0070_0172.
program alloc_char_dummy_given_length
    implicit none
    character(2), allocatable :: z, y
    call assumed(z)
    print *, z, len(z)
    call fixed(y)
    print *, y, len(y)
    call fixed(y)
    print *, allocated(y)
contains
    subroutine assumed(z)
        character(*), allocatable :: z
        print *, allocated(z)
        allocate (z)
        z = "44"
    end subroutine assumed
    subroutine fixed(z)
        character(2), allocatable :: z
        if (allocated(z)) then
            deallocate (z)
        else
            allocate (z)
            z = "ab"
        end if
    end subroutine fixed
end program alloc_char_dummy_given_length
