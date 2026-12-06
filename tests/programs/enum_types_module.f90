! Enumeration types (F2023) in a module: PUBLIC/PRIVATE, generic resolution, components, formatted I/O.
! Output checked with rfortran.
module traffic
implicit none
private
enumeration type, public :: light
  enumerator :: red, amber
  enumerator green
end enumeration type light
enumeration type :: suit
  enumerator :: clubs, diamonds, hearts, spades
end enumeration type
public :: red, amber, green, suit, clubs, diamonds, hearts, spades
public :: describe, advance, signal, cycle_all
type, public :: signal
  integer :: id = 0
  type(light) :: state = red
end type signal
interface describe
  module procedure describe_light, describe_suit, describe_int
end interface
contains
function describe_light(x) result(s)
  type(light), intent(in) :: x
  character(:), allocatable :: s
  select case (x)
  case (red); s = 'stop'
  case (amber); s = 'wait'
  case default; s = 'go'
  end select
end function
function describe_suit(x) result(s)
  type(suit), intent(in) :: x
  character(:), allocatable :: s
  select case (x)
  case (clubs:diamonds); s = 'minor'
  case (hearts:); s = 'major'
  end select
end function
function describe_int(x) result(s)
  integer, intent(in) :: x
  character(:), allocatable :: s
  s = 'integer'
end function
type(light) function advance(x)
  type(light), intent(in) :: x
  integer :: st
  advance = next(x, st)
  if (st /= 0) advance = red
end function
subroutine cycle_all(s)
  type(signal), intent(inout) :: s
  s%state = advance(s%state)
end subroutine
end module traffic

program t
use traffic
implicit none
type(light), parameter :: start = amber
type(light) :: l, ls(4)
type(suit) :: hand(5)
type(signal) :: sig, sigs(2)
integer :: i, st
character(20) :: line
l = start
write (*, '(a,1x,i0)') describe(l), int(l)
do i = 1, 4
  l = advance(l)
  write (*, '(i0,1x,a)') int(l), describe(l)
end do
write (*, '(a,1x,a,1x,a)') describe(hearts), describe(clubs), describe(3)
hand = [suit :: spades, clubs, (suit(i), i = 2, 4)]
write (*, '(5(i0,1x))') int(hand)
write (*, '(5(l1,1x))') hand >= diamonds
write (*, '(5(i0,1x))') int(next(hand(2:4)))
write (*, '(i0,1x,i0)') int(huge(hand)), int(huge(spades))
ls = red
ls(2:3) = [green, amber]
write (*, '(4i2)') ls
sig = signal(7)
call cycle_all(sig)
write (*, '(i0,1x,i0)') sig%id, int(sig%state)
sigs = [signal(1, green), signal(state=amber)]
write (*, '(2(i0,1x,i0,2x))') (sigs(i)%id, int(sigs(i)%state), i = 1, 2)
l = previous(red, st)
write (*, '(i0,1x,i0)') int(l), st
l = previous(green, stat=st)
write (*, '(i0,1x,i0)') int(l), st
line = '3 2'
read (line, '(i2,i2)') l, hand(1)
write (*, '(i0,1x,i0)') int(l), int(hand(1))
write (*, '(b4.4,1x,o3,1x,z2)') green, green, spades
if (l == green .and. hand(1) /= clubs) print '(a)', 'compared'
end program t
