module coreutils__env
  !! Module contains environment-variable parsing helpers.
  implicit none
  private

  public :: get_env_int

contains

!###############################################################################
  function get_env_int(name, default) result(value)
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
    integer :: value
    !! Output

    ! Local variables
    character(len=4096) :: text
    !! Text of the environment variable
    integer :: status, i, n, first, last, sign
    !! Status of the environment variable read, loop index, length of the

    value = default
    text = ''
    call get_environment_variable(name, text, status=status)
    if(status /= 0) return

    text = adjustl(text)
    n = len_trim(text)

    sign = 1
    first = 0
    do i = 1, n
       if(text(i:i) >= '0' .and. text(i:i) <= '9') then
          if(first == 0) first = i
       elseif(first > 0) then
          exit
       elseif(text(i:i) == '-') then
          sign = -1
       elseif(text(i:i) == '+') then
          sign = 1
       end if
    end do
    if(first == 0) return

    last = first
    do while(last < n)
       if(text(last+1:last+1) < '0' .or. text(last+1:last+1) > '9') exit
       last = last + 1
    end do

    read(text(first:last), *, iostat=status) value
    if(status /= 0) then
       value = default
       return
    end if
    value = sign * value

  end function get_env_int
!###############################################################################

end module coreutils__env
