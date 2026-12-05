module coreutils__env
  !! Module contains environment-variable parsing helpers.
  implicit none
  private

  public :: get_env_int

contains

!###############################################################################
  function get_env_int(name, default) result(val)
    !! Read the first integer from an environment variable.
    !!
    !! Returns `default` when the variable is unset, empty or does not contain
    !! an integer. A leading sign (`+` or `-`) is honoured and parsing stops at
    !! the first non-digit after the number, so comma-separated lists such as
    !! "8,4" return 8.
    implicit none

    ! Arguments
    character(len=*), intent(in) :: name
    !! Name of the environment variable
    integer, intent(in) :: default
    !! Value returned when no integer is available
    integer :: val
    !! Output

    ! Local variables
    character(len=:), allocatable :: text, s
    !! Text of the environment variable
    integer :: status, length
    !! io status, length of the environment variable


    val = default
    call get_environment_variable(name, length=length, status=status)
    if(status /= 0) return
    allocate(character(len=length) :: text)
    call get_environment_variable(name, text, status=status)
    if(status /= 0) return

    s = adjustl(trim(text))
    read(s, *, iostat=status) val
    if(status /= 0) then
       val = default
       return
    end if

  end function get_env_int
!###############################################################################

end module coreutils__env
