! list-directed input: r*'quoted', nulls, values across records
program listin1
  implicit none
  integer :: i, j, ios, a(3)
  real :: x, y
  character(len=6) :: c, d, e
  logical :: l
  complex :: z(2)
  character(len=90) :: s, t(3)
  s = "3*'ab c'"
  read (s, *) c, d, e
  print *, c, d, e
  s = "2*abc def"
  read (s, *) c, d, e
  print *, c, d, e
  s = "'a/b' 'c,d' ''"
  read (s, *) c, d, e
  print *, c, '|', d, '|', e, '|'
  t(1) = "1 2"
  t(2) = " 3 'con"
  t(3) = "tin' 5"
  read (t, *) a, c(1:3)
  print *, a, c(1:3)
  s = '2*(1,2)'
  read (s, *) z
  print *, z
  s = "a'b c""d"
  read (s, *) c, d
  print *, c, d
  s = '.t .fx. tRUE'
  read (s, *) l
  s = '  ,5'
  i = 3
  read (s, *) i, j
  print *, i, j
  s = '1 , , 2'
  a = 9
  read (s, *) a
  print *, a
  s = '1'//achar(9)//'2 3'
  read (s, *) a
  print *, a
  s = '4 / 5 6'
  a = 0
  read (s, *) a
  print *, a
  s = '1.5, 2'
  read (s, *) x, y
  print *, x, y
  s = '.5 5. +.5e1 1d0'
  read (s, *) x, y
  print *, x, y
  s = '2*1,3'
  read (s, *) a
  print *, a
  s = '3*'
  a = 7
  read (s, *) a
  print *, a
  s = '10*5'
  read (s, *) a
  print *, a
  s = '1 2 3 junk'
  read (s, *) a
  print *, a
  open (10, status='scratch')
  write (10, '(a)') '1 2', '3 4', '5 6'
  rewind 10
  read (10, *) a
  read (10, *) i
  print *, a, i
  open (11, status='scratch', delim='quote')
  write (11, *) 'a"b', 'c', 5
  rewind 11
  read (11, '(a)') s
  print *, trim(s), '|'
  rewind 11
  read (11, *) c, d, i
  print *, c, d, i
  write (s, *) 1.0, .true., 'xx'
  print *, trim(s), '|'
  s = '(1x, 3( i2 , 2x ) , '' a b '' )'
  print s, 1, 2, 3
  s = '(i 3, f 6 . 2)'
  print s, 1, 2.5
  print '(1x,a)', repeat('x', 200)
end program listin1
