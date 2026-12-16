module cim
  implicit none
  integer, parameter :: dp = kind(1d0)
  character(len=*), parameter :: hex = '0123456789ABCDEF', fruit = 'banana'
  integer, parameter :: ix(4) = (/ index(fruit, 'an'), index(fruit, 'an', back=.true.), &
       scan(fruit, 'n'), verify(fruit, 'ab') /)
  integer, parameter :: mask = ior(ishft(1, 4), ibset(0, 2)), low = iand(not(0), 255)
  integer, parameter :: m1 = modulo(-5, 3), s1 = sign(5, -1), d1 = dim(7, 4), r1 = ishftc(5, -2, 8)
  integer, parameter :: r2 = ibits(202, 1, 5), r3 = ibclr(7, 1), r4 = ieor(6, 3), bits = bit_size(1)
  character(len=1), parameter :: tab = achar(9), big = char(ichar('a') - 32), mid = hex(11:11)
  character(len=*), parameter :: name = trim('abc   ') // adjustl('  x') // repeat('-', 3) // adjustr('y ')
  logical, parameter :: lt = 'a' < 'b', eq = 'a ' == 'a', bt = btest(5, 2), ll = llt('b', 'a')
  complex(dp), parameter :: z = cmplx(1, kind=dp)
  integer, parameter :: near = nint(0.49999999999999994d0)
end module cim
program cintr1
  use cim
  implicit none
  integer, parameter :: n = 3
  real :: a(max(n, 5)), b(ishft(1, n), iand(6, 3)), c(size(a)), d(2 * ubound(a, 1))
  character(len=len_trim('abc  ')) :: w
  character(len=len(w)) :: w2
  integer :: i
  common /blk/ a
  data a /5 * 1.0/
  save b
  b = 2; c = 3; d = 4; w = 'wxyz'; w2 = w
  print *, ix, mask, low, m1, s1, d1, r1, r2, r3, r4, bits
  print *, ichar(tab), big, mid, '[', name, ']', len(name), lt, eq, bt, ll
  print *, z, near
  print *, size(a), shape(b), size(c), size(d), len(w2), w2, sum(a) + sum(b)
  do i = 96, 102, 2
    select case (i)
    case (max(95, 96)); print *, 'first'
    case (ichar('a'):ichar('c')); print *, 'a to c'
    case (ibset(96, 2):); print *, 'd on'
    end select
  end do
  select case (w(1:1))
  case (char(119)); print *, 'w'
  case default; print *, 'not w'
  end select
  call t(4, 'abcde')
contains
  subroutine t(k, s)
    integer, intent(in) :: k
    character(len=*) :: s
    real :: x(max(k, n)), y(len(s)), q(min(k, len(s))), v(size(x))
    character(len=max(k, 2)) :: u
    u = 'abcdefgh'
    print *, size(x), size(y), size(q), size(v), len(u), u
  end subroutine t
end program cintr1
