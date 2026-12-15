program lated2
  implicit none
  integer :: n, total
  n = 2
  call inner()
  call inner()
  print *, total(5), total(6)
  data n /1/
contains
  subroutine inner()
    integer :: c
    c = c + 1
    print *, 'inner', c, n
    data c /10/
  end subroutine inner
end program lated2
integer function total(k)
  integer k
  total = k + s
  s = s + 1.0
  return
  entry other(k)
  other = 0
  data s /4.0/
end function total
