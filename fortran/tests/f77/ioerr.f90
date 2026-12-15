! conditions met among the items, taken by IOSTAT=, ERR= and END=
program ioerr
  implicit none
  integer :: i, j, k, ios, a(5)
  real :: x
  logical :: l
  character(len=10) :: s(2)
  character(len=4) :: w
  s = (/ '12 abc    ', '7         ' /)
  i = -1; j = -1
  read (s(1), *, iostat=ios) i, j
  print *, i, j, ios > 0
  read (s(2), *, iostat=ios) i, j
  print *, i, j, ios < 0
  read (s(2), *, iostat=ios) i
  print *, i, ios
  read (s(1), *, err=10, end=20) i, j
  print *, 'no'
  go to 30
10 print *, 'err'
  go to 30
20 print *, 'end'
30 read (s(2), *, err=40, end=50) i, j
  print *, 'no'
40 print *, 'err'
50 print *, 'end'
  write (w, '(i8)', iostat=ios) 5
  print *, ios /= 0
  write (w, '(i4)', iostat=ios) 5
  print *, ios, w
  read (s(1), '(f5.0)', iostat=ios) x
  print *, ios > 0
  read (s(1), '(l3)', iostat=ios) l
  print *, ios > 0
  open (10, file='n.txt')
  write (10, '(a)') '1 2 3', 'x', '4 5 6', '7'
  rewind 10
  do k = 1, 4
    read (10, *, iostat=ios) a(1:3)
    if (ios /= 0) then
      print *, 'bad', k, ios > 0
    else
      print *, a(1:3)
    end if
  end do
  w = '(i2'
  read (s(1), w, iostat=ios) i
  print *, ios > 0
  print *, 'done'
end program ioerr
