! an item under a descriptor not its type's is an error, as bad fields and formats are
program fmtmis1
  implicit none
  integer :: i, ios
  real :: x
  logical :: l
  character(len=12) :: c
  character(len=40) :: s
  c = '12'
  write (s, '(i3)', iostat=ios) 1.5
  print *, ios > 0
  write (s, '(f5.1)', iostat=ios) 3
  print *, ios > 0
  write (s, '(i3)', iostat=ios) 'abc'
  print *, ios > 0
  write (s, '(i3)', iostat=ios) .true.
  print *, ios > 0
  write (s, '(f5.1)', iostat=ios) 'ab'
  print *, ios > 0
  read (c, '(i3)', iostat=ios) x
  print *, ios > 0
  read (c, '(f3.1)', iostat=ios) i
  print *, ios > 0
  read (c, '(i3)', iostat=ios) l
  print *, ios > 0
  read (c, '(i3)', iostat=ios) s
  print *, ios > 0
  c = '123456789'
  read (c, '(z9)', iostat=ios) i
  print *, ios > 0
  c = "2*'5'"
  read (c, *, iostat=ios) i
  print *, ios > 0
  c = '1e'
  read (c, '(f5.0)', iostat=ios) x
  print *, ios > 0
  c = '1..5'
  read (c, '(f5.0)', iostat=ios) x
  print *, ios > 0
  s = '(i3.5)'
  write (c, s, iostat=ios) 1
  print *, ios > 0
end program fmtmis1
