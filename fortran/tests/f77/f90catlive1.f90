program cat3
  implicit none
  character(len=100) :: a, b
  character(len=34000) :: p, q
  character(len=6) :: w(3)
  integer :: n, i
  a = 'first'; b = 'second'; n = 6
  print *, '[', trim(a) // trim(b) // trim(f(n)), ']'
  print *, '[', repeat(trim(a), n - 4) // adjustl(b(1:n)) // trim(f(n)) // trim(a), ']'
  p = repeat('a', len(p)); q = repeat('b', len(q))
  print *, trim(p)//'x' == trim(q)//'x', trim(p)//'x' < trim(q)//'x', len(trim(p)//trim(q))
  call s(trim(p)//'1', trim(q)//'2')
  print *, trim(r(5))
  w = (/ 'one   ', 'two   ', 'three ' /)
  do i = 1, 3
    call s3(trim(w(i))//'+', trim(w(4 - i)), trim(a)//trim(w(i)))
    select case (trim(w(i))//trim(f(3)))
    case ('oneqzz'); print *, 'first'
    case ('twoqzz'); print *, 'second'
    case default; print *, 'third'
    end select
  end do
  print *, (trim(w(i)) // ',' // trim(w(4 - i)) // ';', i = 1, 3)
contains
  function f(k)
    integer :: k, i
    character(len=20) :: f, t
    t = 'q'
    do i = 1, 20000
      t = trim(t(1:1)) // 'zz'
      if (trim(t) // 'a' == 'b' // repeat('c', k)) print *, 'x'
    end do
    f = t
  end function f
  recursive function r(k) result(t)
    integer, intent(in) :: k
    character(len=60) :: t
    t = '.'
    if (k > 0) t = trim(r(k - 1)) // char(48 + k) // trim(r(k - 2))
  end function r
  subroutine s(x, y)
    character(len=*) :: x, y
    print *, x(1:1), y(1:1), x(len(x):), y(len(y):)
  end subroutine s
  subroutine s3(x, y, z)
    character(len=*) :: x, y, z
    print *, x // y // z, len(x // y // z)
  end subroutine s3
end program cat3
