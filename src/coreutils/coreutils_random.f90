module coreutils__random
  !! Module contains various random number generation procedures.
  use coreutils__kind, only: real32
  use coreutils__const, only: pi
  use coreutils__error, only: print_warning
  implicit none

  private
  public :: box_muller

contains

!###############################################################################
  function box_muller(n, m) result(normal)
    !! Generate matrix of standard normal random numbers using the Box-Muller
    !! consine branch
    implicit none

    ! Arguments
    integer, intent(in) :: n, m
    !! Dimensions of the output matrix.
    real(real32) :: normal(n, m)
    !! Output matrix of standard normal random numbers.

    ! Local variables
    real(real32), target :: u1(n*m)
    real(real32) :: u2(n*m)
    !! Flat, contiguous scratch arrays for uniform random numbers.
    real(real32), parameter :: twopi = 2.0 * pi
    real(real32), parameter :: negtwo = -2.0_real32
    real(real32), parameter :: tiny = 1.0e-7_real32

    ! Two contiguous draws: RNG fills flat arrays with no stride
    call random_number(u1)
    call random_number(u2)
    where (u1 < tiny)
       u1 = tiny
    end where

    ! Elementwise Box-Muller over contiguous memory
    u1 = sqrt(negtwo * log(u1)) * cos(twopi * u2)

    ! Copy back into the (n,m) result
    block
      real(real32), pointer :: normal_view(:,:)
      normal_view(1:n, 1:m) => u1
      normal = normal_view
    end block

  end function box_muller
!###############################################################################

end module coreutils__random
