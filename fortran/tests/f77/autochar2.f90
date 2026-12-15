! More automatic CHARACTER objects: passed on as (*) dummies, in a
! RECURSIVE unit, read into and reversed as an array.
subroutine show(t)
  character(len=*) :: t
  print *, '<', t, '>', len(t)
end subroutine show
recursive subroutine r(n)
  integer :: n
  character(len=n) :: mine
  mine = repeat(char(64 + n), n)
  if (n > 1) call r(n - 1)
  call show(mine)
end subroutine r
subroutine io(n)
  integer :: n
  character(len=n), dimension(2) :: v
  character(len=20) :: buf
  buf = 'alphabeta'
  read (buf, '(2A)') v
  write (*, '(A, "/", A)') v
  v = v(2:1:-1)
  print *, v
end subroutine io
program p
  call r(3)
  call io(4)
  call io(5)
end program p
