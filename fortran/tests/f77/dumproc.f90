! dummy procedures described by interface bodies
module dumprocm
  implicit none
contains
  subroutine run(f, p)
    interface
      function f(v)
        real, intent(in) :: v(:)
        double precision :: f
      end function f
      subroutine p(x, n)
        double precision, intent(in) :: x
        integer, intent(in), optional :: n
      end subroutine p
    end interface
    real :: a(3)
    a = (/ 1.0, 2.0, 3.0 /)
    call p(f(a(1:3:2)))
    call p(n=4, x=f(a))
    call again(f, a)
  end subroutine run
  subroutine again(g, b)
    interface
      function g(v)
        real, intent(in) :: v(:)
        double precision :: g
      end function g
    end interface
    real, intent(in) :: b(:)
    print *, g(b)
  end subroutine again
  function half(v)
    real, intent(in) :: v(:)
    double precision :: half
    half = sum(v) / 2
  end function half
  subroutine note(x, n)
    double precision, intent(in) :: x
    integer, intent(in), optional :: n
    print *, x, present(n)
  end subroutine note
end module dumprocm
program dumproc
  use dumprocm
  implicit none
  call run(half, note)
end program dumproc
