! DATA in a module, and a unit after it with DATA among its statements:
! the module's END is no statement to read ahead from
module lated3m
  implicit none
  integer j
  data j /1/
end module lated3m
program lated3
  use lated3m
  implicit none
  integer :: i
  i = i + j
  print *, i, j
  data i /41/
end program lated3
