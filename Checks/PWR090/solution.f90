! PWR090: Avoid using compiler-specific Fortran libraries

program solution
  implicit none

  character(len=256) :: homeDir
  integer :: length, status

  call get_environment_variable("HOME", homeDir, length, status)
  if (status == 0 .and. length > 0) then
    print *, "HOME = ", trim(homeDir)
  end if
end program solution
