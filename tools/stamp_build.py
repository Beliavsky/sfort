"""Write src/sf_build_info.f90, the module holding sfort's version (from
fpm.toml), the git commit it is built from and the date of the build, which
`sfort --version` and COMPILER_VERSION() report.

    python tools/stamp_build.py           # stamp: the commit and today's date
    python tools/stamp_build.py --reset   # as committed: commit and date unknown
    python tools/stamp_build.py --check   # is the committed file current?

Run it before `fpm build` (the release workflow does), and with --reset after
it, so that the working copy stays as committed. Only sf_driver and the
intrinsics submodule use the module, so a stamp recompiles just those."""
import datetime, os, re, subprocess, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
TARGET = os.path.join(ROOT, "src", "sf_build_info.f90")
REL = "src/sf_build_info.f90"

TEMPLATE = """\
! SPDX-License-Identifier: MIT
!> sfort's version, and the git commit and date of the build, which
!> `sfort --version` and COMPILER_VERSION of ISO_FORTRAN_ENV report. Written
!> by tools/stamp_build.py (the version from fpm.toml): as committed, the
!> commit and date are "unknown"; a stamped build has them.
module sf_build_info
    implicit none
    private
    public :: SFORT_VERSION, SFORT_COMMIT, SFORT_BUILT, sfort_version_text

    character(*), parameter :: SFORT_VERSION = '{version}' !! from fpm.toml
    character(*), parameter :: SFORT_COMMIT = '{commit}' !! git's short hash; "+dirty" with uncommitted changes
    character(*), parameter :: SFORT_BUILT = '{built}' !! the date of the build, yyyy-mm-dd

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
"""


def version():
    text = open(os.path.join(ROOT, "fpm.toml"), encoding="utf-8").read()
    m = re.search(r'^version\s*=\s*"([^"]+)"', text, re.M)
    if not m:
        sys.exit("stamp_build.py: no version in fpm.toml")
    return m.group(1)


def git(*args):
    try:
        r = subprocess.run(["git", *args], cwd=ROOT, capture_output=True, text=True)
    except OSError:
        return None
    return r.stdout.strip() if r.returncode == 0 else None


# What goes into the executables: a change elsewhere (docs, tests, tools)
# does not make a build "+dirty".
SOURCES = ["src", "app", "sfix", "fpm.toml"]


def commit():
    """The short hash, with "+dirty" when a tracked file of the sources
    (SOURCES) other than this module differs from it; "unknown" outside a git
    checkout."""
    h = git("rev-parse", "--short", "HEAD")
    if not h:
        return "unknown"
    status = git("status", "--porcelain", "--untracked-files=no", "--", *SOURCES) or ""
    changed = [l[3:] for l in status.splitlines() if l[3:].strip() != REL]
    return h + ("+dirty" if changed else "")


def text(stamped):
    if stamped:
        c, b = commit(), datetime.datetime.now(datetime.timezone.utc).strftime("%Y-%m-%d")
    else:
        c, b = "unknown", "unknown"
    return TEMPLATE.format(version=version(), commit=c, built=b)


def main():
    args = sys.argv[1:]
    if args == ["--check"]:
        want = text(False)
        have = open(TARGET, encoding="utf-8", newline="").read() if os.path.exists(TARGET) else ""
        if have != want:
            sys.exit("stamp_build.py: src/sf_build_info.f90 is stamped or out of date with fpm.toml; "
                     "run python tools/stamp_build.py --reset")
        return
    if args not in ([], ["--reset"]):
        sys.exit(__doc__)
    new = text(args == [])
    old = open(TARGET, encoding="utf-8", newline="").read() if os.path.exists(TARGET) else ""
    if new != old:  # (unchanged: fpm need not recompile)
        with open(TARGET, "w", encoding="utf-8", newline="\n") as f:
            f.write(new)
    print(re.search(r"SFORT_COMMIT = '([^']*)'", new).group(1), re.search(r"SFORT_BUILT = '([^']*)'", new).group(1))


if __name__ == "__main__":
    main()
