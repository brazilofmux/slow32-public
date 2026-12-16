module m
  implicit none
  integer, parameter :: k1 = index(substring='b', string='abc'), k2 = max(a1=3, a2=4), kk = len(string='hello')
  integer, parameter :: r8 = kind(x=1d0)
contains
  elemental integer function scale2(x, i)
    integer, intent(in) :: x, i
    scale2 = x * 10 + i
  end function scale2
  integer function scan(x, set)
    integer, intent(in) :: x, set
    scan = x - set
  end function scan
end module m
program kwintr1
  use m
  implicit none
  integer :: v(4), w(4), i, n(2)
  real :: x(4)
  real(kind=r8) :: d
  character(len=3) :: c(3)
  character(len=len(string='abcd')) :: s
  logical :: l, ll(4)
  complex :: z(2)
  v = (/ 5, -6, 7, -8 /)
  x = (/ 1.5, -2.5, 3.5, -4.5 /)
  c = (/ 'abc', 'bca', 'xyz' /)
  d = 2.5d0
  s = repeat(ncopies=2, string='xy')
  print *, k1, k2, kk, s
  w = mod(p=3, a=v)
  print *, w, modulo(p=3, a=v), abs(a=v), sign(b=-1, a=v)
  print *, index(string=c, substring='b'), index(back=.true., string='bob', substring='b'), verify(set='abc', string=c)
  print *, scan(set=2, x=5), scale2(i=1, x=v)
  print *, ishftc(size=4, i=v(1:2), shift=1), ishftc(v, 4), ishftc(shift=-4, i=255)
  print *, real(a=v, kind=r8), real(kind=r8, a=1), int(a=x), nint(a=x), aint(kind=r8, a=x)
  z = cmplx(y=x(1:2), x=x(3:4))
  print *, z, cmplx(x=1, kind=r8), cmplx(1d0, kind=4)
  if (btest(pos=0, i=v(1))) print *, 'odd', ibits(len=2, pos=1, i=v(1))
  do i = min(a2=1, a1=2), max(a1=1, a2=3)
    print *, i, char(kind=1, i=64 + i)
  end do
  i = 0
  call mvbits(to=i, from=7, len=3, frompos=0, topos=4)
  print *, i
  if (i > 0) call mvbits(1, 0, 1, topos=0, to=i)
  print *, i
  print *, transfer(mold=1, source=1.0), transfer(v, mold=(/ 0 /), size=2)
  l = .false.
  ll = v > 0
  print *, sum(v, l), sum(v, .true.), sum(v, v > 0), maxloc(v, mask=l), maxloc(v, 1, .not. l), maxval(v, l)
  print *, sum(reshape(v, (/ 2, 2 /)), 1, l), product(reshape(v, (/ 2, 2 /)), dim=2, mask=.not. l)
  print *, 'mod(a=1)', "index(string='x')", len(string='a=b')
  where (mod(a=v, p=2) == 0) w = 0
  print *, w
end program kwintr1
