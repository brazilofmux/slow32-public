! substrings of no characters: constant and run-time bounds past each other (F90 6.1.1)
program substr0
  implicit none
  character(len=8) :: w, t
  integer :: i, j
  w = 'ABCDEFGH'
  i = 5; j = 2
  t = 'xxxxxxxx'
  t = w(i:j)
  print *, '[', t, ']', len(w(i:j)), len(w(3:2)), len(w(9:8))
  print *, '[', w(i:j) // w(1:0) // 'Z', ']'
  t(i:j) = 'QQ'
  print *, t
end program substr0
