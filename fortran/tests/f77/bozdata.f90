! Binary, octal and hexadecimal constants in DATA (F90 5.2.9; O and Z
! are MIL-STD-1753's too); B was refused.  STOP 'text' writes its text
! to standard error, where it was dropped, and the status is 0.
program bozdata
  integer :: m, n, k, z
  data m /B'101'/, n /O'17'/, k /Z'7FFFFFFF'/, z /B'0'/
  print *, m, n, k, z
  stop 'done'
end program bozdata
