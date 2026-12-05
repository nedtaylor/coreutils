program test_env
  use, intrinsic :: iso_fortran_env, only: error_unit
  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
  use coreutils, only: get_env_int
  implicit none

  logical :: success = .true.
  character(len=*), parameter :: name = 'COREUTILS_TEST_GET_ENV_INT'
  integer, parameter :: fallback = -7

  interface
     function c_setenv(var_name, value, overwrite) bind(C, name="setenv") result(rc)
       import :: c_char, c_int
       character(kind=c_char), intent(in) :: var_name(*), value(*)
       integer(c_int), value, intent(in) :: overwrite
       integer(c_int) :: rc
     end function c_setenv

     function c_unsetenv(var_name) bind(C, name="unsetenv") result(rc)
       import :: c_char, c_int
       character(kind=c_char), intent(in) :: var_name(*)
       integer(c_int) :: rc
     end function c_unsetenv
  end interface

  call unset_env(name)
  call check('unset variable', get_env_int(name, fallback), fallback)

  call set_env(name, '12')
  call check('integer value', get_env_int(name, fallback), 12)

  call set_env(name, '8,4')
  call check('comma list', get_env_int(name, fallback), 8)

  call set_env(name, '-5')
  call check('negative value', get_env_int(name, fallback), -5)

  call set_env(name, '+6')
  call check('positive sign', get_env_int(name, fallback), 6)

  call set_env(name, ' 9')
  call check('leading space', get_env_int(name, fallback), 9)

  call set_env(name, 'not-a-number')
  call check('malformed value', get_env_int(name, fallback), fallback)

  call set_env(name, '')
  call check('empty value', get_env_int(name, fallback), fallback)

  call unset_env(name)

  !-----------------------------------------------------------------------------
  ! check for any failed tests
  !-----------------------------------------------------------------------------
  write(*, *) "----------------------------------------"
  if(success) then
     write(*, *) 'test_env passed all tests'
  else
     write(error_unit, *) 'test_env failed one or more tests'
     stop 1
  end if

contains

!###############################################################################
  subroutine check(label, actual, expected)
    character(len=*), intent(in) :: label
    integer, intent(in) :: actual, expected

    if(actual /= expected) then
       write(error_unit, *) 'Error: ', trim(label), ' mismatch.'
       write(error_unit, *) 'Actual: ', actual
       write(error_unit, *) 'Expected: ', expected
       success = .false.
    end if
  end subroutine check
!###############################################################################


!###############################################################################
  subroutine set_env(var_name, value)
    character(len=*), intent(in) :: var_name, value
    integer(c_int) :: rc

    rc = c_setenv(trim(var_name) // c_null_char, trim(value) // c_null_char, 1_c_int)
    if(rc /= 0) then
       write(error_unit, *) 'Error: could not set ', trim(var_name)
       stop 1
    end if
  end subroutine set_env

  subroutine unset_env(var_name)
    character(len=*), intent(in) :: var_name
    integer(c_int) :: rc

    rc = c_unsetenv(trim(var_name) // c_null_char)
    if(rc /= 0) then
       write(error_unit, *) 'Error: could not unset ', trim(var_name)
       stop 1
    end if
  end subroutine unset_env
!###############################################################################

end program test_env
