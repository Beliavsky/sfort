! Local variables and named constants nothing refers to: the backend leaves
! them out (-Wunused and -Wunused-parameter report them,
! tests/errors/warn_unused*.f90), those of BLOCK constructs too, and a
! constant used only in the declaration of one left out, and variables
! named only by DATA (with their DATA sets); but not dummies,
! function results, kinds used only in literals (1.5_wp), nor variables
! referred to only by an internal procedure, DATA, COMMON, NAMELIST or
! IOMSG=.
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
    integer, parameter :: wp = kind(1d0), only_bound = 8
    real :: scratch_buf(k), bounded_spare(only_bound)
    integer :: by_data, in_common, in_list, by_host
    integer :: data_spare_a, data_spare_b(3), data_mixed, data_kept, i_d
    data data_spare_a /1/, (data_spare_b(i_d), i_d = 1, 3) /3*0/
    data data_mixed, data_kept /2, 3/
    character(len=k) :: label
    data by_data /7/
    common /shared/ in_common
    namelist /nml/ in_list
    by_host = 3 + data_kept
    label = 'ab'
    call show()
    block
        integer :: block_spare, block_used
        integer, parameter :: block_const = 2
        block_used = 1
        print *, block_used + 2.5_wp
    end block
contains
    subroutine show()
        print *, k, by_data, by_host, label
    end subroutine show
end subroutine report

program unused_locals
    use stats
    implicit none
    real :: never_read_array(100)
    integer :: i, ios, num
    character(60) :: msg_only
    character(1) :: text
    call report(5)
    text = 'x'
    read (text, *, iostat=ios, iomsg=msg_only) num
    print *, ios /= 0
    print *, mean([(real(i), i = 1, 4)], 0)
end program unused_locals
! EMIT-LACKS: spare_count
! EMIT-LACKS: unused_limit
! EMIT-LACKS: scratch_buf
! EMIT-LACKS: bounded_spare
! EMIT-LACKS: only_bound
! EMIT-LACKS: never_read_array
! EMIT-LACKS: block_spare
! EMIT-LACKS: block_const
! EMIT-LACKS: data_spare_a
! EMIT-LACKS: data_spare_b
! EMIT-CONTAINS: unused_dummy
! EMIT-CONTAINS: block_used
! EMIT-CONTAINS: by_data
! EMIT-CONTAINS: data_mixed
! EMIT-CONTAINS: in_common
! EMIT-CONTAINS: in_list
! EMIT-CONTAINS: wp = kind(1d0)
! EMIT-CONTAINS: character(len=60) :: msg_only
