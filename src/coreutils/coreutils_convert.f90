module coreutils__convert
  !! Module contains data-conversion utilities.
  !!
  !! Conversion helpers preserve values exactly where the underlying
  !! representation allows it.
  use, intrinsic :: iso_fortran_env, only: int32, int64
  use coreutils__kind, only: real32
  implicit none
  private

  public :: encode_real32, decode_real32

  interface encode_real32
    !! Encode a `real32` as an integer using a scalar integer mold of the
    !! desired storage kind.
    !!
    !! `storage` selects the returned integer kind and supplies the mold used
    !! by `transfer`; its value is otherwise ignored.
    module procedure encode_real32_int
    module procedure encode_real32_int32
    module procedure encode_real32_int64
  end interface encode_real32

  interface decode_real32
    !! Decode integer bits into a `real32`.
    !!
    !! The kind of `bits` selects the specific procedure.
    module procedure decode_real32_int32
    module procedure decode_real32_int64
  end interface decode_real32

contains

!###############################################################################
  pure integer function encode_real32_int(value) result(bits)
    !! Encode a `real32` as an `int` bit pattern (i.e. default integer compiled).
    implicit none

    ! Arguments
    real(real32), intent(in) :: value
    !! Value to encode
    bits = transfer(value, 1)
  end function encode_real32_int
!-------------------------------------------------------------------------------
  pure integer(int32) function encode_real32_int32(value, storage) result(bits)
    !! Encode a `real32` as an `int32` bit pattern.
    implicit none

    ! Arguments
    real(real32), intent(in) :: value
    !! Value to encode
    integer(int32), intent(in) :: storage
    !! A scalar integer of the desired storage kind

    bits = transfer(value, storage)

  end function encode_real32_int32
!-------------------------------------------------------------------------------
  pure integer(int64) function encode_real32_int64(value, storage) result(bits)
    !! Encode a `real32` as an `int64` bit pattern.
    !!
    !! The low 32 bits hold the `real32` pattern; the upper 32 bits are a sign
    !! extension of those bits.
    implicit none

    ! Arguments
    real(real32), intent(in) :: value
    !! Value to encode
    integer(int64), intent(in) :: storage
    !! A scalar integer of the desired storage kind

    ! Local variables
    integer(int32) :: bits32
    !! Bit pattern of the `real32` value

    bits32 = transfer(value, 0_int32)
    bits = int(bits32, kind(storage))

  end function encode_real32_int64
!###############################################################################


!###############################################################################
  pure real(real32) function decode_real32_int32(bits) result(value)
    !! Decode an `int32` bit pattern into a `real32`.
    implicit none

    ! Arguments
    integer(int32), intent(in) :: bits
    !! Bit pattern to decode

    value = transfer(bits, 0.0_real32)

  end function decode_real32_int32
!-------------------------------------------------------------------------------
  pure real(real32) function decode_real32_int64(bits) result(value)
    !! Decode an `int64` bit pattern into a `real32`.
    !!
    !! The upper 32 bits are expected to be a sign extension of the low 32
    !! bits, as produced by `encode_real32_int64`.
    implicit none

    ! Arguments
    integer(int64), intent(in) :: bits
    !! Bit pattern to decode

    value = transfer(int(bits, int32), 0.0_real32)

  end function decode_real32_int64
!###############################################################################

end module coreutils__convert
