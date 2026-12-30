! The host of a URL: a name, an address of IPv4 or IPv6. Source: url.spec.whatwg.org/#host-parsing
module url_hosts
  use, intrinsic :: iso_fortran_env, only: int64
  use html_charsets, only: is_utf_8
  use html_letters, only: add_text, hex_value, is_digit, lower
  use url_names, only: name_to_ascii
  use url_signs, only: add_encoded, add_decoded, control_set
  implicit none
  private
  public :: add_host, read_ipv6

  character(len=*), parameter :: forbidden = achar(0)//achar(9)//achar(10)//achar(13)//' #/:<>?@[\]^|'

contains

  subroutine add_host(host, is_special, text, n, is_right)       ! to text, in its normal form
    character(len=*), intent(in) :: host
    logical, intent(in) :: is_special                ! the names of http, https and so on
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    logical, intent(out) :: is_right
    integer :: pieces(8)
    if (host(1:1) == '[') then
      is_right = host(len(host):) == ']' .and. len(host) > 2
      if (is_right) call read_ipv6(host(2:len(host) - 1), pieces, is_right)
      if (is_right) call add_ipv6(pieces, text, n)
    else if (is_special) then
      call add_name(host, text, n, is_right)
    else
      is_right = scan(host, forbidden) == 0
      if (is_right) call add_encoded(text, n, host, control_set)
    end if
  end subroutine add_host

  subroutine add_name(host, text, n, is_right)
    character(len=*), intent(in) :: host
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    logical, intent(out) :: is_right
    character(len=:), allocatable :: decoded
    integer :: length, first, i
    integer(int64) :: address
    logical :: is_plain, is_address
    is_plain = verify(host, 'abcdefghijklmnopqrstuvwxyz0123456789-.') == 0
    first = n + 1
    if (is_plain) then
      call add_text(text, n, host)
      is_right = .true.
    else
      length = 0
      call add_decoded(decoded, length, host)
      if (length == 0) call add_text(decoded, length, '')
      if (any([(iachar(decoded(i:i)) > 127, i=1, length)])) then
        is_right = is_utf_8(decoded(1:length))
        if (is_right) call name_to_ascii(decoded(1:length), text, n, is_right)
        if (.not. is_right) return
      else
        call add_text(text, n, lower(decoded(1:length)))
      end if
      is_right = n >= first
      do i = first, n
        if (text(i:i) <= ' ' .or. text(i:i) == '%' .or. text(i:i) == achar(127)) is_right = .false.
        if (index(forbidden, text(i:i)) > 0) is_right = .false.
      end do
    end if
    if (.not. is_right) return
    call read_ipv4(text(first:n), address, is_address, is_right)
    if (.not. is_address .or. .not. is_right) return
    n = first - 1
    do i = 3, 0, -1
      call add_number(text, n, int(mod(address/256_int64**i, 256_int64)), 10)
      if (i > 0) call add_text(text, n, '.')
    end do
  end subroutine add_name

  ! is_address: the last part is a number, so that the name is an address or wrong
  pure subroutine read_ipv4(name, address, is_address, is_right)
    character(len=*), intent(in) :: name
    integer(int64), intent(out) :: address
    logical, intent(out) :: is_address, is_right
    integer(int64) :: part
    integer :: last, first, count, dot
    logical :: is_number
    address = 0
    is_right = .true.
    last = len(name)
    if (name(last:last) == '.') last = last - 1
    first = index(name(1:last), '.', back=.true.) + 1
    call read_number(name(first:last), part, is_number)
    is_address = is_number .or. (last >= first .and. verify(name(first:last), '0123456789') == 0)
    if (.not. is_address) return
    is_right = .false.
    count = 0
    first = 1
    do
      dot = index(name(first:last), '.')
      if (dot == 0) dot = last - first + 2
      call read_number(name(first:first + dot - 2), part, is_number)
      count = count + 1
      if (.not. is_number .or. count > 4) return
      first = first + dot
      if (first > last) exit
      if (part > 255) return
      address = 256*address + part
    end do
    if (part >= 256_int64**(5 - count)) return
    address = address*256_int64**(5 - count) + part
    is_right = .true.
  end subroutine read_ipv4

  pure subroutine read_number(text, number, is_number)           ! 12, 0x1f or 017. Large ones become 2**40
    character(len=*), intent(in) :: text
    integer(int64), intent(out) :: number
    logical, intent(out) :: is_number
    integer :: base, first, i, digit
    number = 0
    is_number = .false.
    if (len(text) == 0) return
    base = 10
    first = 1
    if (len(text) > 1 .and. text(1:1) == '0') then
      base = 8
      first = 2
      if (text(2:2) == 'x' .or. text(2:2) == 'X') then
        base = 16
        first = 3
      end if
    end if
    do i = first, len(text)
      digit = hex_value(text(i:i))
      if (digit < 0 .or. digit >= base) return
      number = min(number*base + digit, 2_int64**40)
    end do
    is_number = .true.
  end subroutine read_number

  pure subroutine read_ipv6(text, pieces, is_right)
    character(len=*), intent(in) :: text
    integer, intent(out) :: pieces(8)
    logical, intent(out) :: is_right
    integer :: at, count, gap, value, digits, more
    is_right = .false.
    pieces = 0
    at = 1
    count = 0
    gap = -1                                         ! pieces before ::
    if (len(text) < 2) return
    if (text(1:1) == ':') then
      if (text(2:2) /= ':') return
      at = 3
      gap = 0
    end if
    do while (at <= len(text))
      if (count == 8) return
      if (text(at:at) == ':') then
        if (gap >= 0) return
        at = at + 1
        gap = count
        cycle
      end if
      call read_piece(text, at, value, digits)
      if (at <= len(text)) then
        if (text(at:at) == '.') then
          if (digits == 0 .or. count > 6) return
          at = at - digits
          call read_dotted(text(at:), pieces(count + 1:count + 2), is_right)
          if (.not. is_right) return
          is_right = .false.
          count = count + 2
          exit
        end if
        if (text(at:at) /= ':' .or. at == len(text)) return
        at = at + 1
      end if
      count = count + 1
      pieces(count) = value
    end do
    if (gap >= 0) then
      more = count - gap
      if (count == 8 .and. more > 0) return          ! :: stands for at least one piece
      pieces(8 - more + 1:8) = pieces(gap + 1:count)
      pieces(gap + 1:8 - more) = 0
    else if (count /= 8) then
      return
    end if
    is_right = .true.
  end subroutine read_ipv6

  pure subroutine read_piece(text, at, value, digits)
    character(len=*), intent(in) :: text
    integer, intent(inout) :: at
    integer, intent(out) :: value, digits
    value = 0
    digits = 0
    do while (at <= len(text) .and. digits < 4)
      if (hex_value(text(at:at)) < 0) return
      value = 16*value + hex_value(text(at:at))
      at = at + 1
      digits = digits + 1
    end do
  end subroutine read_piece

  pure subroutine read_dotted(text, pieces, is_right)            ! four decimal numbers at the end of an address of IPv6
    character(len=*), intent(in) :: text
    integer, intent(out) :: pieces(2)
    logical, intent(out) :: is_right
    integer :: at, k, numbers(4), digits
    is_right = .false.
    pieces = 0
    numbers = 0
    at = 1
    do k = 1, 4
      digits = 0
      do while (at <= len(text))
        if (.not. is_digit(text(at:at))) exit
        if (digits > 0 .and. numbers(k) == 0) return
        numbers(k) = 10*numbers(k) + hex_value(text(at:at))
        if (numbers(k) > 255) return
        digits = digits + 1
        at = at + 1
      end do
      if (digits == 0) return
      if (k == 4) exit
      if (at > len(text)) return
      if (text(at:at) /= '.') return
      at = at + 1
    end do
    is_right = at > len(text)
    pieces = [256*numbers(1) + numbers(2), 256*numbers(3) + numbers(4)]
  end subroutine read_dotted

  subroutine add_ipv6(pieces, text, n)               ! the first of the longest rows of zeros becomes ::
    integer, intent(in) :: pieces(8)
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    integer :: i, k, first, longest
    longest = 1
    first = 0
    do i = 1, 8
      k = i
      do while (k <= 8)
        if (pieces(k) /= 0) exit
        k = k + 1
      end do
      if (k - i > longest) then
        longest = k - i
        first = i
      end if
    end do
    call add_text(text, n, '[')
    i = 1
    do while (i <= 8)
      if (i == first) then
        call add_text(text, n, '::')
        i = i + longest
        cycle
      end if
      call add_number(text, n, pieces(i), 16)
      i = i + 1
      if (i <= 8 .and. i /= first) call add_text(text, n, ':')
    end do
    call add_text(text, n, ']')
  end subroutine add_ipv6

  recursive subroutine add_number(text, n, value, base)
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    integer, intent(in) :: value, base
    character(len=16), parameter :: digits = '0123456789abcdef'
    if (value >= base) call add_number(text, n, value/base, base)
    call add_text(text, n, digits(mod(value, base) + 1:mod(value, base) + 1))
  end subroutine add_number
end module url_hosts
