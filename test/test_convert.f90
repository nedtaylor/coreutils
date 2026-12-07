program test_convert
  use, intrinsic :: iso_fortran_env, only: int32, int64, error_unit
  use coreutils, only: encode_real32, decode_real32, real32
  implicit none

  logical :: success = .true.
  integer :: i
  real(real32), parameter :: values(6) = [ &
       0.0_real32, 1.0_real32, -1.5_real32, 0.1_real32, &
       huge(1.0_real32), tiny(1.0_real32) ]

  do i = 1, size(values)
     call check_real('default integer round-trip', &
          decode_real32(encode_real32(values(i))), values(i))
  end do

  do i = 1, size(values)
     call check_real('int32 round-trip', &
          decode_real32(encode_real32(values(i), 0_int32)), values(i))
     call check_real('int64 round-trip', &
          decode_real32(encode_real32(values(i), 0_int64)), values(i))
  end do

  call check_int32('int32 bit pattern', &
       encode_real32(1.0_real32, 0_int32), transfer(1.0_real32, 0_int32))

  call check_int64('int64 bit pattern', &
       encode_real32(1.0_real32, 0_int64), &
       int(transfer(1.0_real32, 0_int32), int64))

  ! Values with the sign bit set exercise the sign extension of the upper bits.
  call check_int64('int64 sign extension', &
       encode_real32(-1.5_real32, 0_int64), &
       int(transfer(-1.5_real32, 0_int32), int64))

  !-----------------------------------------------------------------------------
  ! check for any failed tests
  !-----------------------------------------------------------------------------
  write(*, *) "----------------------------------------"
  if(success) then
     write(*, *) 'test_convert passed all tests'
  else
     write(error_unit, *) 'test_convert failed one or more tests'
     stop 1
  end if

contains

!###############################################################################
  subroutine check_real(label, actual, expected)
    character(len=*), intent(in) :: label
    real(real32), intent(in) :: actual, expected

    if(actual /= expected) then
       write(error_unit, *) 'Error: ', trim(label), ' mismatch.'
       write(error_unit, *) 'Actual: ', actual
       write(error_unit, *) 'Expected: ', expected
       success = .false.
    end if
  end subroutine check_real
!###############################################################################

!###############################################################################
  subroutine check_int32(label, actual, expected)
    character(len=*), intent(in) :: label
    integer(int32), intent(in) :: actual, expected

    if(actual /= expected) then
       write(error_unit, *) 'Error: ', trim(label), ' mismatch.'
       write(error_unit, *) 'Actual: ', actual
       write(error_unit, *) 'Expected: ', expected
       success = .false.
    end if
  end subroutine check_int32
!###############################################################################

!###############################################################################
  subroutine check_int64(label, actual, expected)
    character(len=*), intent(in) :: label
    integer(int64), intent(in) :: actual, expected

    if(actual /= expected) then
       write(error_unit, *) 'Error: ', trim(label), ' mismatch.'
       write(error_unit, *) 'Actual: ', actual
       write(error_unit, *) 'Expected: ', expected
       success = .false.
    end if
  end subroutine check_int64
!###############################################################################

end program test_convert
