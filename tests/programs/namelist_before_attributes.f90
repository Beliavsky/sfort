! Attribute statements after a NAMELIST statement, which is part of the
! specification part (Fujitsu suite 0072_0002).
subroutine s1
    namelist /nam/ k1
    integer :: k1
    pointer :: c
    dimension b(2)
    allocate (c)
    c = 1.5
    b = 2
    k1 = 3
    print *, c, b, k1
    write (*, nam)
    deallocate (c)
end subroutine s1

program namelist_before_attributes
    call s1
end program namelist_before_attributes
! SFORT-OPTIONS: --implicit-typing
