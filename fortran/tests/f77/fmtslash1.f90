! 2/ is // (F90 10.6.2): the records counted in a file, some of them empty
program fmtslash1
  implicit none
  integer :: n, ios
  character(len=10) :: s
  open (10, status='scratch')
  write (10, '(a,2/,a,3/,a)') 'a', 'b', 'c'
  rewind 10
  n = 0
  do
    read (10, '(a)', iostat=ios) s
    if (ios /= 0) exit
    n = n + 1
    print *, n, '[', s, ']'
  end do
  rewind 10
  read (10, '(2/,a)') s
  print *, s
end program fmtslash1
