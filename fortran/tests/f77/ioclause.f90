! IOSTAT= and ERR= of an error among a statement's items
program ioclause
  implicit none
  integer :: i, j, ios, n
  integer, allocatable :: v(:)
  character(len=60) :: s
  type pt
    integer :: x
    real :: y
  end type pt
  type(pt) :: p
  s = '3 10 20 30'
  read (s, *, iostat=ios) n
  allocate (v(n))
  read (s, *) n, (v(i), i = 1, n)
  print *, v
  s = '4 x'
  read (s, *, iostat=ios) p
  print *, p%x, ios > 0
  s = '4 2.5'
  read (s, *, iostat=ios) p
  print *, p%x, p%y, ios
  do i = 1, 3
    s = merge('q ', '5 ', i == 2)
    read (s, *, err=9) j
    print *, i, j
    cycle
9   print *, i, 'err'
  end do
  call sub(ios)
  print *, ios > 0
  write (s, '(3i2)', iostat=ios) (f(i), i = 1, 3)
  print *, trim(s), ios
contains
  integer function f(k)
    integer, intent(in) :: k
    f = k * 2
  end function f
  subroutine sub(st)
    integer, intent(out) :: st
    real :: x(4)
    s = '1.0 2.0 oops 3'
    read (s, *, iostat=st) x
    print *, x(1:2)
  end subroutine sub
end program ioclause
