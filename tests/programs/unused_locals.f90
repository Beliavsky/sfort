! Local variables nothing refers to: the backend leaves them out (and
! -Wunused reports them, tests/errors/warn_unused.f90), but not dummies,
! function results, named constants, nor variables referred to only by an
! internal procedure, DATA, COMMON or NAMELIST.
module stats
    implicit none
contains
    real function mean(x, unused_dummy) result(m)
        real, intent(in) :: x(:)
        integer :: unused_dummy
        integer :: spare_count
        integer, parameter :: unused_limit = 10
        m = sum(x)/size(x)
    end function mean
end module stats

subroutine report(k)
    implicit none
    integer, intent(in) :: k
    real :: scratch_buf(k)
    integer :: by_data, in_common, in_list, by_host
    character(len=k) :: label
    data by_data /7/
    common /shared/ in_common
    namelist /nml/ in_list
    by_host = 3
    label = 'ab'
    call show()
contains
    subroutine show()
        print *, k, by_data, by_host, label
    end subroutine show
end subroutine report

program unused_locals
    use stats
    implicit none
    real :: never_read_array(100)
    integer :: i
    call report(5)
    print *, mean([(real(i), i = 1, 4)], 0)
end program unused_locals
! EMIT-LACKS: spare_count
! EMIT-LACKS: scratch_buf
! EMIT-LACKS: never_read_array
! EMIT-CONTAINS: unused_dummy
! EMIT-CONTAINS: unused_limit
! EMIT-CONTAINS: by_data
! EMIT-CONTAINS: in_common
! EMIT-CONTAINS: in_list
