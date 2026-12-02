! OPTIONAL ALLOCATABLE dummy arrays: present or absent, INTENT(OUT) and
! INTENT(INOUT), and passed on to another procedure's OPTIONAL argument.
module groups
    implicit none
contains
    subroutine split_runs(ivec, ipos, num, values)
        integer, intent(in) :: ivec(:)
        integer, intent(out), allocatable :: ipos(:)
        integer, intent(out), optional, allocatable :: num(:), values(:)
        integer :: i, ng, jpos(size(ivec))
        ng = 1
        jpos(1) = 1
        do i = 2, size(ivec)
            if (ivec(i) /= ivec(i - 1)) then
                ng = ng + 1
                jpos(ng) = i
            end if
        end do
        allocate (ipos(ng))
        ipos = jpos(:ng)
        if (present(values)) values = ivec(ipos)
        if (present(num)) then
            allocate (num(ng))
            do i = 1, ng - 1
                num(i) = ipos(i + 1) - ipos(i)
            end do
            num(ng) = size(ivec) - ipos(ng) + 1
        end if
    end subroutine split_runs

    subroutine grow(x, extra)
        integer, intent(inout), allocatable :: x(:)
        integer, intent(in), optional :: extra
        if (present(extra)) then
            x = [x, extra]
        else
            x = [x, 0]
        end if
    end subroutine grow

    subroutine report(ivec, num)
        integer, intent(in) :: ivec(:)
        integer, intent(out), optional, allocatable :: num(:)
        integer, allocatable :: ipos(:)
        call split_runs(ivec, ipos, num)
        print *, 'runs start at', ipos, present(num)
    end subroutine report
end module groups

program optional_allocatable
    use groups
    implicit none
    integer, allocatable :: ipos(:), num(:), values(:), x(:)
    call split_runs([1, 1, 2, 2, 2, 5], ipos)
    print *, ipos, allocated(num), allocated(values)
    call split_runs([1, 1, 2, 2, 2, 5], ipos, num)
    print *, ipos, num, allocated(values)
    call split_runs([7, 7, 7, 3], ipos, values=values, num=num)
    print *, ipos, num, values
    x = [1]
    call grow(x)
    call grow(x, 9)
    print *, x
    call report([4, 4, 6])
    call report([4, 4, 6], num)
    print *, num
end program optional_allocatable
