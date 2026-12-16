! A main program with no PROGRAM statement and nothing before its CONTAINS.
subroutine t
  print *, 'never'
end subroutine
contains
  subroutine s
    print *, 'nor this'
  end subroutine
end
