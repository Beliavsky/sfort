program stop_message
  implicit none
  print *, 'done soon'
  stop 'finished early'
  print *, 'not reached'
end program stop_message
