! References to signs, such as &amp; &#8364; &#x20AC;. Source: html.spec.whatwg.org/multipage/parsing.html#character-reference-state
module html_references
  use html_entity_table, only: entity_names, entity_starts, entity_codes, entities_with_two, second_codes, last_of_letter
  use html_letters, only: is_letter, is_digit, hex_value, add_code, add_text
  implicit none
  private
  public :: add_reference, decode_references

  integer, parameter :: windows_1252(0:31) = [8364, 129, 8218, 402, 8222, 8230, 8224, 8225, 710, 8240, 352, 8249, 338, 141, &
    381, 143, 144, 8216, 8217, 8220, 8221, 8226, 8211, 8212, 732, 8482, 353, 8250, 339, 157, 382, 376]

contains

  ! What source(at:) means, which begins with &, goes to text. at is then behind it
  subroutine add_reference(source, at, in_attribute, text, n)
    character(len=*), intent(in) :: source
    integer, intent(inout) :: at
    logical, intent(in) :: in_attribute
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    integer :: entity, length, k
    character(len=1) :: next
    next = ' '
    if (at < len(source)) next = source(at + 1:at + 1)
    if (next == '#') then
      call add_number(source, at, text, n)
      return
    end if
    entity = 0
    if (is_letter(next)) call find_entity(source, at + 1, entity, length)
    if (entity > 0 .and. in_attribute) then
      if (source(at + length:at + length) /= ';' .and. at + length < len(source)) then
        next = source(at + length + 1:at + length + 1)
        if (next == '=' .or. is_letter(next) .or. is_digit(next)) entity = 0
      end if
    end if
    if (entity == 0) then
      call add_text(text, n, '&')
      at = at + 1
      return
    end if
    call add_code(text, n, entity_codes(entity))
    do k = 1, size(entities_with_two)
      if (entities_with_two(k) == entity) call add_code(text, n, second_codes(k))
    end do
    at = at + length + 1
  end subroutine add_reference

  ! The longest name that source(from:) begins with. The names are sorted, and those with a common beginning lie together
  pure subroutine find_entity(source, from, entity, length)
    character(len=*), intent(in) :: source
    integer, intent(in) :: from
    integer, intent(out) :: entity, length
    integer :: low, high, k, letter
    entity = 0
    length = 0
    letter = iachar(source(from:from)) - 64
    low = last_of_letter(letter) + 1
    high = last_of_letter(letter + 1)
    k = 1
    do while (low <= high)
      if (entity_starts(low + 1) - entity_starts(low) == k) then
        entity = low
        length = k
      end if
      if (from + k > len(source)) exit
      call narrow(source(from + k:from + k), k, low, high)
      k = k + 1
    end do
  end subroutine find_entity

  pure subroutine narrow(c, k, low, high)            ! to the names with c behind their first k signs
    character(len=1), intent(in) :: c
    integer, intent(in) :: k
    integer, intent(inout) :: low, high
    integer :: first, last, a, b, middle
    a = low
    b = high + 1
    do while (a < b)
      middle = (a + b)/2
      if (letter_of(middle, k) < iachar(c)) then
        a = middle + 1
      else
        b = middle
      end if
    end do
    first = a
    b = high + 1
    do while (a < b)
      middle = (a + b)/2
      if (letter_of(middle, k) <= iachar(c)) then
        a = middle + 1
      else
        b = middle
      end if
    end do
    last = a - 1
    low = first
    high = last
  end subroutine narrow

  pure integer function letter_of(entity, k)         ! behind its first k signs, 0 if there is none
    integer, intent(in) :: entity, k
    integer :: at
    letter_of = 0
    at = entity_starts(entity) + k
    if (at < entity_starts(entity + 1)) letter_of = iachar(entity_names(at:at))
  end function letter_of

  subroutine add_number(source, at, text, n)
    character(len=*), intent(in) :: source
    integer, intent(inout) :: at, n
    character(len=:), allocatable, intent(inout) :: text
    integer :: base, k, code, digit, first
    base = 10
    k = at + 2
    if (k <= len(source)) then
      if (source(k:k) == 'x' .or. source(k:k) == 'X') then
        base = 16
        k = k + 1
      end if
    end if
    first = k
    code = 0
    do while (k <= len(source))
      digit = hex_value(source(k:k))
      if (digit < 0 .or. digit >= base) exit
      code = min(base*code + digit, 1114112)
      k = k + 1
    end do
    if (k == first) then
      call add_text(text, n, source(at:k - 1))
      at = k
      return
    end if
    if (k <= len(source)) then
      if (source(k:k) == ';') k = k + 1
    end if
    at = k
    if (code == 0 .or. code > 1114111 .or. (code >= 55296 .and. code < 57344)) code = 65533
    if (code >= 128 .and. code < 160) code = windows_1252(code - 128)
    call add_code(text, n, code)
  end subroutine add_number

  ! A text outside of a page, for example of a feed
  subroutine decode_references(source, text, n)
    character(len=*), intent(in) :: source
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(out) :: n
    integer :: at, next
    n = 0
    at = 1
    do while (at <= len(source))
      next = index(source(at:), '&')
      if (next == 0) next = len(source) - at + 2
      call add_text(text, n, source(at:at + next - 2))
      at = at + next - 1
      if (at <= len(source)) call add_reference(source, at, .false., text, n)
    end do
  end subroutine decode_references
end module html_references
