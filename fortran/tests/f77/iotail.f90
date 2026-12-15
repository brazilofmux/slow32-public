! a file overwritten shorter, its unit reopened or the program ended with no CLOSE
program iotail
  implicit none
  integer :: i, j, ios
  character(len=40) :: s
  open (10, file='a.txt')
  do i = 1, 9
    write (10, *) 'line', i
  end do
  rewind 10
  write (10, '(a)') 'first'
  open (10, file='b.txt')         ! closes a.txt: cut after first
  write (10, '(a)') 'b1'
  write (10, '(a)') 'b2'
  backspace 10
  read (10, '(a)') s
  print *, trim(s)
  read (10, '(a)', iostat=ios) s
  print *, ios
  close (10)
  open (11, file='a.txt', status='old')
  j = 0
  do
    read (11, '(a)', iostat=ios) s
    if (ios /= 0) exit
    j = j + 1
  end do
  print *, 'a.txt', j, ios < 0
  rewind (11)
  write (11, '(a)') 'x'           ! ends with no CLOSE
end program iotail
