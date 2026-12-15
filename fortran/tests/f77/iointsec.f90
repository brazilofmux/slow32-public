! ... an assumed-shape dummy's section copied back, a POINTER's target
program iointsec
  implicit none
  character(len=4) :: b(2,3)
  character(len=4), pointer :: q(:)
  character(len=4), target :: z(3)
  integer :: i, ios, k(3)
  b = '-'
  call t(b(1, :))
  print *, b
  call t(b(:, 2))
  print *, b
  q => z
  write (q, '(i3)') 1, 2, 3
  print *, z
  read (q, *) k
  print *, k
  write (z, '(i3)', iostat=ios) 1, 2, 3, 4
  print *, ios /= 0
contains
  subroutine t(c)
    character(len=*), intent(inout) :: c(:)
    integer :: j
    write (c, '(i2)') (j, j = 1, size(c))
  end subroutine t
end program iointsec
