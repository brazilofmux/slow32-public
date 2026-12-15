! the same inside an actual's subscripts and beside pointers
program nestact2
  implicit none
  integer :: k(4), j
  character(len=3) :: c(4)
  real :: r(4)
  integer, pointer :: p
  k = (/ 4, 3, 2, 1 /)
  c = (/ 'aaa', 'bbb', 'ccc', 'ddd' /)
  r = (/ 1.5, 2.5, 3.5, 4.5 /)
  allocate (p)
  p = 3
  call ch(c(tot(k(3:4))))
  call rl(r(tot(k(4:3:-1))))
  call ch(c(tot(k(3:4)))(1:2))
  call rl(r(len3(c(1:2))))
  call ptr(p)
  call rl(r(ptrv(p)))
contains
  integer function tot(v)
    integer, intent(in) :: v(:)
    tot = sum(v)
  end function tot
  integer function len3(v)
    character(len=*), intent(in) :: v(:)
    len3 = len(v) - 1
  end function len3
  integer function ptrv(q)
    integer, pointer :: q
    ptrv = q
  end function ptrv
  subroutine ch(s)
    character(len=*), intent(in) :: s
    print *, s, len(s)
  end subroutine ch
  subroutine rl(x)
    real, intent(in) :: x
    print *, x
  end subroutine rl
  subroutine ptr(q)
    integer, pointer :: q
    print *, q
  end subroutine ptr
end program nestact2
