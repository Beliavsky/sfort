! Two modules used together may have different entities of the same name,
! directly or through a module that uses both, as long as the name is not
! referenced (F2018 14.2.2).
module use_ambiguous_a
    implicit none
    integer :: x = 1, y = 2
end module use_ambiguous_a
module use_ambiguous_b
    implicit none
    integer :: x = 3, z = 4
end module use_ambiguous_b
module use_ambiguous_c
    use use_ambiguous_a
    use use_ambiguous_b
    implicit none
end module use_ambiguous_c
program use_ambiguous_unreferenced
    use use_ambiguous_c
    implicit none
    print *, y, z
    call inner()
contains
    subroutine inner()
        use use_ambiguous_a, only: w => x
        print *, w
    end subroutine inner
end program use_ambiguous_unreferenced
