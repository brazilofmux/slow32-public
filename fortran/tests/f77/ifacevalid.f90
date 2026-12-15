! what the argument, INTENT and PURE checks must let by
module m
  implicit none
  integer, parameter :: wp = 8
  type cell
    integer :: n
    integer, pointer :: p
  end type cell
contains
  subroutine apply(f, x, k)
    interface
      function f(x)
        integer, intent(in) :: x
        integer :: f
      end function f
    end interface
    real(wp), intent(out) :: x
    integer, intent(in) :: k
    x = f(k)
  end subroutine apply
  integer function dbl(x)
    integer, intent(in) :: x
    dbl = 2 * x
  end function dbl
  subroutine fill(a, n)
    integer, intent(in) :: n
    integer, intent(out) :: a(n)
    a = n
  end subroutine fill
  subroutine poke(c)
    type(cell), intent(in) :: c
    c%p = 42
  end subroutine poke
  elemental subroutine bump(i)
    integer, intent(inout) :: i
    i = i + 1
  end subroutine bump
  pure subroutine twice(i, j)
    integer, intent(in) :: i
    integer, intent(out) :: j
    j = 2 * i
  end subroutine twice
  subroutine chars(c, n)
    integer, intent(in) :: n
    character(len=1), intent(in) :: c(n)
    print *, c(n:1:-1)
  end subroutine chars
  subroutine swap(i, j)
    integer, intent(inout) :: i, j
    integer :: t
    t = i; i = j; j = t
  end subroutine swap
end module m
program ifacevalid
  use m
  implicit none
  real(8) :: y
  integer :: v(6), j
  integer, target :: t
  type(cell) :: c
  call apply(dbl, y, 21)
  print *, y
  v = 0
  call fill(v(3), 2)
  call fill(v(5:6), 2)
  print *, v
  c%p => t
  call poke(c)
  print *, t
  call bump(v)
  call bump(v((2):(3)))
  print *, v
  call twice(4, j)
  call swap(v(1), j)
  print *, v(1), j
  call chars('abcd', 4)
end program ifacevalid
