! A submodule may end with a bare END, as a module may (F2018).
module submodule_bare_end_m
    implicit none
    integer :: k = 0
    interface
        module subroutine s()
        end subroutine s
    end interface
end module submodule_bare_end_m

submodule (submodule_bare_end_m) submodule_bare_end_s
    implicit none
contains
    module subroutine s()
        k = k + 1
    end subroutine s
end

program submodule_bare_end
    use submodule_bare_end_m
    implicit none
    call s
    call s
    print *, k
end program submodule_bare_end
