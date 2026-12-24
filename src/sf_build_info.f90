! SPDX-License-Identifier: MIT
!> sfort's version, and the git commit and date of the build, which
!> `sfort --version` and COMPILER_VERSION of ISO_FORTRAN_ENV report. Written
!> by tools/stamp_build.py (the version from fpm.toml): as committed, the
!> commit and date are "unknown"; a stamped build has them.
module sf_build_info
    implicit none
    private
    public :: SFORT_VERSION, SFORT_COMMIT, SFORT_BUILT, sfort_version_text

    character(*), parameter :: SFORT_VERSION = '0.2.0' !! from fpm.toml
    character(*), parameter :: SFORT_COMMIT = 'unknown' !! git's short hash; "+dirty" with uncommitted changes
    character(*), parameter :: SFORT_BUILT = 'unknown' !! the date of the build, yyyy-mm-dd

contains

    !> "sfort 0.2.0 (33e2a49, 2026-12-23)", without what is unknown; extra, if
    !> given, is added in the parentheses.
    function sfort_version_text(extra) result(s)
        character(*), intent(in), optional :: extra
        character(:), allocatable :: s, inside
        inside = ''
        if (SFORT_COMMIT /= 'unknown') inside = SFORT_COMMIT
        if (SFORT_BUILT /= 'unknown') inside = join(inside, SFORT_BUILT, ', ')
        if (present(extra)) inside = join(inside, extra, '; ')
        s = 'sfort '//SFORT_VERSION
        if (len(inside) > 0) s = s//' ('//inside//')'
    end function sfort_version_text

    !> a and b, with sep between them when both are given.
    pure function join(a, b, sep) result(s)
        character(*), intent(in) :: a, b, sep
        character(:), allocatable :: s
        if (len(a) == 0) then
            s = b
        else
            s = a//sep//b
        end if
    end function join

end module sf_build_info
