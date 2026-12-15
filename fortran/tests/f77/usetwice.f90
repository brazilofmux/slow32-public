! one entity by two modules is no conflict; nor is a name not referred to,
! nor a generic the two share; a rename settles one
module twa
  implicit none
  integer :: k = 1, n = 5
  real, parameter :: pi = 3.0
  interface g
    module procedure gi
  end interface
contains
  subroutine gi(i)
    integer, intent(in) :: i
    print *, 'int', i
  end subroutine gi
  subroutine tick
    k = k + 1
  end subroutine tick
end module twa
module twb
  use twa
  implicit none
  integer :: own = 7
end module twb
module twc
  implicit none
  integer :: n = 6
  interface g
    module procedure gr
  end interface
contains
  subroutine gr(x)
    real, intent(in) :: x
    print *, 'real', x
  end subroutine gr
end module twc
program usetwice
  use twa
  use twb
  use twc, cn => n
  implicit none
  call tick
  print *, k, pi, own, n, cn
  call g(1)
  call g(2.0)
  call inner
contains
  subroutine inner
    use twc, only: n
    print *, n, k
  end subroutine inner
end program usetwice
