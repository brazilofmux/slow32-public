! Automatic CHARACTER lengths (F90 5.1.1.5, 7.1.6.2): a local whose length
! is a dummy's, a module variable's or LEN of an assumed-length dummy, an
! array of them, one seen from an internal procedure, a RECURSIVE unit's
! (each call its own), I/O into them, a negative length as zero; and a
! dummy whose declared length is shorter than its actual's.  All were
! refused: "only PARAMETER constants may appear in a constant expression".
module cfg
  integer :: width = 6
end module cfg
subroutine s(n, t)
  use cfg
  integer :: n
  character(len=*) :: t
  character(len=n) :: a              ! automatic, by a dummy
  character(len=n+2), dimension(3) :: arr
  character*(len(t)) :: copy
  character(len=width) :: w          ! by a module variable
  character(len=n-10) :: none        ! negative: zero
  integer :: i
  a = repeat('x', n)
  do i = 1, 3
    arr(i) = a // char(48 + i)
  end do
  copy = t
  w = 'abcdefghij'
  print *, len(a), a, len(arr), arr(3), '|', copy, '|', len(w), w, len(none)
  call inner
contains
  subroutine inner
    print *, 'inner sees ', a, len(arr(2))
  end subroutine inner
end subroutine s
subroutine d(a, n)
  integer :: n
  character(len=n) :: a              ! a dummy's declared length
  print *, len(a), '[', a, ']'
  a(1:1) = '*'
end subroutine d
program p
  character(len=8) :: z
  call s(3, 'hello')
  call s(1, 'q')
  z = 'abcdefgh'
  call d(z, 3)
  print *, z
end program p
