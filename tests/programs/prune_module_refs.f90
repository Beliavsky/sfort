! The backend leaves out module entities nothing kept refers to, but these
! are references: the kind of a literal (sp of 1.0_sp, in another
! constant's initializer), and an IOMSG= variable.
module kinds_m
    implicit none
    integer, parameter :: sp = kind(1.0)
    integer, parameter :: wide = selected_real_kind(2*precision(1.0_sp))
    character(80) :: last_msg
end module kinds_m

module io_m
    use kinds_m, only: wide, last_msg
    implicit none
contains
    subroutine try_read(text)
        character(*), intent(in) :: text
        real(wide) :: x
        integer :: ios
        read (text, *, iostat=ios, iomsg=last_msg) x
        print *, ios /= 0, x > 0
    end subroutine try_read
end module io_m

program prune_module_refs
    use io_m, only: try_read
    implicit none
    call try_read('1.5')
end program prune_module_refs
! EMIT-CONTAINS: sp = kind(1.0)
! EMIT-CONTAINS: character(len=80) :: last_msg
