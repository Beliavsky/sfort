module table
    implicit none
contains
    integer function pick(v, i)
        integer, intent(in) :: v(:), i
        pick = v(i)
    end function pick
end module table
