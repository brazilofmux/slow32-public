! A local of more than 64 KB is static, as gfortran makes it; on the
! 1 MB stack each of these faulted, the CHARACTER scalars too.  A
! RECURSIVE unit's arrays stay each call's own.
module work
contains
  real function wsum(n)
    integer, intent(in) :: n
    real :: w(300000)
    integer :: i
    do i = 1, n
      w(i) = i
    end do
    wsum = sum(w(1:n))
  end function wsum
end module work

subroutine tiny(k)
  integer :: k
  double precision :: a(200000)
  a(k) = k
  print *, a(k)
end subroutine tiny

subroutine twod(n)
  integer :: n
  double precision :: b(400, 400)
  b = 1d0
  b(n, n) = 2d0
  print *, sum(b)
end subroutine twod

recursive subroutine deep(level, mine)
  integer :: level, mine
  integer :: c(20000)
  c = level
  if (level < 3) call deep(level + 1, mine)
  mine = mine + c(20000)
end subroutine deep

subroutine text
  character(len=2000000) :: t
  t = 'begin'
  t(2000000:) = 'z'
  print *, len_trim(t), t(1:5), t(2000000:)
end subroutine text

subroutine outer
  call text
  call tiny(150000)
  call tiny(7)
end subroutine outer

program bigloc
  use work
  integer :: t
  character(len=16777216) :: whole
  whole = 'main'
  call outer
  print *, len(whole), whole(1:4)
  call twod(9)
  t = 0
  call deep(1, t)
  print *, t
  print *, wsum(1000), wsum(10)
end program bigloc
