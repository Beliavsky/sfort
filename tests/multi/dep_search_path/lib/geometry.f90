module geometry
implicit none
interface
   module real function area(r)
      real, intent(in) :: r
   end function area
end interface
end module geometry
