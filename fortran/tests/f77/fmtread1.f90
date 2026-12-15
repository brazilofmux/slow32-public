! long and deep formats, Z into a REAL, fields read under P
program fmtread1
  implicit none
  integer :: i, u
  real :: x, y(3)
  double precision :: d
  logical :: l
  character(len=3) :: c
  character(len=3000) :: f
  character(len=60) :: s
  s = '3FC00000 3ff8000000000000'
  read (s, '(z8,1x,z16)') x, d
  print *, x, d
  s = "12 2*'a b' 3*.true."
  f = '('
  do i = 1, 300
    f(2 + (i-1)*8:) = "' ab',i3,"
    if (i < 300) f(2 + (i-1)*8 + 8:) = ','
  end do
  f = '(' // repeat('i3,1x,', 300) // 'i3)'
  write (*, f) (mod(i, 100), i = 1, 301)
  f = repeat('(', 20) // 'i3' // repeat(')', 20)
  write (*, f) 1, 2
  s = '1 2 3'
  s = '  1.5  2.5  3.5'
  read (s, '(3f5.1)') y
  print *, y
  s = '15 25 35'
  read (s, '(f3.1,2pf3.1,0pf3.1)') y
  print *, y
  s = 't,f'
  read (s, '(l1)') l
  print *, l
end program fmtread1
