! an INTEGER is no T or F, a LOGICAL no number, and neither past its range
program rdlog1
  implicit none
  type pt
    integer :: i
    logical :: l
  end type pt
  type(pt) :: p
  integer :: i, ios, k(2)
  logical :: l, m(2)
  character(len=24) :: s
  s = 'forty true'
  i = 7
  read (s, *, iostat=ios) i
  print *, i, ios > 0
  read (s, *, iostat=ios) l
  print *, l, ios
  s = '1 2'
  l = .true.
  read (s, *, iostat=ios) l
  print *, l, ios > 0
  s = '.false. tall'
  read (s, *) m
  print *, m
  s = '12, .true.'
  read (s, *) p
  print *, p
  s = '99999999999'
  read (s, *, iostat=ios) i
  print *, ios > 0
  read (s, '(i11)', iostat=ios) i
  print *, ios > 0
  s = '-2147483647 2147483647'
  read (s, *) k
  print *, k
end program rdlog1
