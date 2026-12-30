! Signs that stand in a URL as % and two digits. Source: url.spec.whatwg.org/#percent-encoded-bytes
module url_signs
  use html_letters, only: add_text, hex_value, make_room
  implicit none
  private
  public :: add_encoded, add_decoded, control_set, fragment_set, query_set, special_query_set, path_set, user_set

  integer, parameter :: control_set = 1, fragment_set = 2, query_set = 3, special_query_set = 4, path_set = 5, user_set = 6
  character(len=*), parameter :: sets(6) = [character(len=24) :: '', '"<>`', '"#<>', '"#<>''', '"#<>?^`{}', &
                                            '"#<>?^`{}/:;=@[\]|']
  integer :: c, k
  logical, parameter :: is_encoded(0:255, 6) = reshape([((c < 32 .or. c > 126 .or. (c == 32 .and. k > 1) .or. &
                                                          index(trim(sets(k)), achar(c)) > 0, c=0, 255), k=1, 6)], [256, 6])

contains

  subroutine add_encoded(text, n, part, set)
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    character(len=*), intent(in) :: part
    integer, intent(in) :: set
    character(len=16), parameter :: digits = '0123456789ABCDEF'
    integer :: i, code
    call make_room(text, n, 3*len(part))
    do i = 1, len(part)
      code = iachar(part(i:i))
      if (is_encoded(code, set)) then
        text(n + 1:n + 3) = '%'//digits(code/16 + 1:code/16 + 1)//digits(mod(code, 16) + 1:mod(code, 16) + 1)
        n = n + 3
      else
        n = n + 1
        text(n:n) = part(i:i)
      end if
    end do
  end subroutine add_encoded

  subroutine add_decoded(text, n, part)              ! bytes, which need not be UTF-8
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    character(len=*), intent(in) :: part
    integer :: i, high, low
    call make_room(text, n, len(part))
    i = 1
    do while (i <= len(part))
      n = n + 1
      text(n:n) = part(i:i)
      i = i + 1
      if (part(i - 1:i - 1) /= '%' .or. i + 1 > len(part)) cycle
      high = hex_value(part(i:i))
      low = hex_value(part(i + 1:i + 1))
      if (high < 0 .or. low < 0) cycle
      text(n:n) = achar(16*high + low)
      i = i + 2
    end do
  end subroutine add_decoded
end module url_signs
