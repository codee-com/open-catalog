! PWR090: Avoid using compiler-specific Fortran libraries

program example
  use ifport
  implicit none

  character(len=256) :: homeDir
  integer :: length

  length = getenvqq("HOME", homeDir)
  if (length > 0) then
    print *, "HOME = ", trim(homeDir)
  end if
end program example
