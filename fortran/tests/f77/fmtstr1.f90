! structures, array constructors, a format in a CHARACTER array
module m
  implicit none
  type pt
    integer :: i
    real :: x
    character(len=3) :: c
    logical :: l
  end type pt
end module m
program fmtstr1
  use m
  implicit none
  type(pt) :: p, q(2)
  integer :: i, ios
  character(len=40) :: s
  character(len=8) :: cc(3)
  p = pt(1, 2.5, 'abc', .true.)
  q = p
  print '(i3,f5.1,1x,a,l3)', p, q
  print *, p
  write (s, '(i3,f5.1,a3,l2)') p
  read (s, '(i3,f5.1,a3,l2)') q(1)
  print *, q(1)
  print 10, (i, i*1.5, i = 1, 3)
10 format (3(i2, ':', f4.1, :, ', '))
  print '(3(a,:,", "))', 'a', 'b'
  write (*, '(a)', advance='no') 'abc'
  write (*, '(t2,a)') 'X'
  write (*, '(a,tl1)', advance='no') 'abc'
  write (*, '(a)') 'X'
  cc = (/ '(i3,    ', '  f6.2, ', ' a)     ' /)
  print cc, 5, 1.5, 'z'
  read (*, '(i3)', iostat=ios) i
  print *, ios < 0
  print '(1x,i3)', (/ 1, 2, 3 /)
  print '(3(1x,i3))', reshape((/ 1, 2, 3, 4, 5, 6 /), (/ 2, 3 /))
  print '(a,i0,a)', 'n=', 42, '.'
  print '(f0.3,1x,f0.0,1x,f0.1)', 3.14159, 2.0, -0.25
end program fmtstr1
