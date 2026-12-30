! The tests of the web platform for the character sets of East Asia. They are pages and scripts for a browser, of which this reads
!   *_chars.html          <span data-cp="4E00" data-bytes="B0 EC">, a sign and its bytes
!   *_errors.html         <span>wrong bytes</span>, and *-decode-errors.html with assert_equals(nodes[0].textContent, "expected")
!   *-decoder.any.js      decode([0x81, 0x40], "\u4E02", "what is tested")
module asian_tests
  use html_charsets, only: decode_text, find_charset
  use html_letters, only: add_code
  use test_files, only: count_test
  implicit none
  private
  public :: test_signs, test_wrong_bytes, test_scripts

  character(len=*), parameter :: hex_digits = '0123456789ABCDEF'

contains

  subroutine test_signs(name, label, text, passed, failed)
    character(len=*), intent(in) :: name, label, text
    integer, intent(inout) :: passed, failed
    character(len=:), allocatable :: code, bytes
    integer :: at
    at = 1
    do
      call next_between(text, ' data-cp="', '"', at, code)
      if (at == 0) exit
      call next_between(text, ' data-bytes="', '"', at, bytes)
      ! what only an encoder does: these are read again as \, ~ and U+FF0D
      if ((code == 'A5' .and. bytes == '5C') .or. (code == '203E' .and. bytes == '7E') .or. code == '2212') cycle
      call compare(name, label, from_hex(bytes), sign(code), passed, failed)
    end do
  end subroutine test_signs

  subroutine test_wrong_bytes(name, label, page, script, passed, failed)
    character(len=*), intent(in) :: name, label, page, script
    integer, intent(inout) :: passed, failed
    character(len=:), allocatable :: bytes, wanted
    integer :: at, there
    at = 1
    there = 1
    do
      call next_between(page, '<span>', '</span>', at, bytes)
      if (at == 0) exit
      call next_between(script, '].textContent, "', '");', there, wanted)
      ! after half a sign the page of the test goes on with </span>, whose < is read again
      call compare(name, label, bytes, wanted, passed, failed)
    end do
  end subroutine test_wrong_bytes

  subroutine test_scripts(name, label, text, passed, failed)
    character(len=*), intent(in) :: name, label, text
    integer, intent(inout) :: passed, failed
    character(len=:), allocatable :: list, wanted, digits
    integer :: at, i
    at = 1
    do
      call next_between(text, '[0x', ']', at, list)
      if (at == 0) exit
      call next_between(text, '"', '"', at, wanted)
      digits = ''
      list = 'x'//list
      do i = 1, len(list) - 2
        if (list(i:i) == 'x') digits = digits//upper(list(i + 1:i + 2))
      end do
      call compare(name, label, from_hex(digits), without_escapes(wanted), passed, failed)
    end do
  end subroutine test_scripts

  subroutine compare(name, label, bytes, wanted, passed, failed)
    character(len=*), intent(in) :: name, label, bytes, wanted
    integer, intent(inout) :: passed, failed
    character(len=:), allocatable :: text
    integer :: length
    logical :: is_known
    call decode_text(bytes, find_charset(label), text, length, is_known)
    call count_test(is_known .and. text(1:length) == wanted .and. length == len(wanted), name//' '//label, bytes, wanted, &
                    text(1:length), passed, failed)
  end subroutine compare

  subroutine next_between(text, before, behind, at, found)       ! at = 0: there is none
    character(len=*), intent(in) :: text, before, behind
    integer, intent(inout) :: at
    character(len=:), allocatable, intent(out) :: found
    integer :: first, last
    found = ''
    first = index(text(at:), before)
    if (first > 0) then
      first = first + at - 1 + len(before)
      last = index(text(first:), behind) + first - 2
      found = text(first:last)
      first = last + 1
    end if
    at = first
  end subroutine next_between

  pure function from_hex(text) result(bytes)                     ! with blanks between them or not
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: bytes
    integer :: i
    bytes = ''
    i = 1
    do while (i < len(text))
      if (text(i:i) /= ' ') then
        bytes = bytes//achar(value(text(i:i + 1)))
        i = i + 1
      end if
      i = i + 1
    end do
  end function from_hex

  pure integer function value(digits)
    character(len=*), intent(in) :: digits
    integer :: i
    value = 0
    do i = 1, len(digits)
      value = 16*value + index(hex_digits, upper(digits(i:i))) - 1
    end do
  end function value

  pure function upper(text)
    character(len=*), intent(in) :: text
    character(len=len(text)) :: upper
    integer :: i
    upper = text
    do i = 1, len(text)
      if (text(i:i) >= 'a' .and. text(i:i) <= 'z') upper(i:i) = achar(iachar(text(i:i)) - 32)
    end do
  end function upper

  function sign(code) result(text)                               ! or several, with blanks between their numbers
    character(len=*), intent(in) :: code
    character(len=:), allocatable :: text
    character(len=:), allocatable :: room
    integer :: n, first, last
    n = 0
    allocate (character(len=64) :: room)
    first = 1
    do while (first <= len(code))
      last = index(code(first:)//' ', ' ') + first - 2
      call add_code(room, n, value(code(first:last)))
      first = last + 2
    end do
    text = room(1:n)
  end function sign

  function without_escapes(text) result(plain)                   ! \u4E02, \u{10000}, \x0D, and the sign itself after others
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: plain
    integer :: i, last
    plain = ''
    i = 1
    do while (i <= len(text))
      last = i
      if (text(i:i) /= '\') then
        plain = plain//text(i:i)
      else if (text(i + 1:i + 1) == 'u' .and. text(i + 2:i + 2) == '{') then
        last = index(text(i:), '}') + i - 1
        plain = plain//sign(text(i + 3:last - 1))
      else if (text(i + 1:i + 1) == 'u') then
        last = i + 5
        plain = plain//sign(text(i + 2:last))
      else if (text(i + 1:i + 1) == 'x') then
        last = i + 3
        plain = plain//sign(text(i + 2:last))
      else
        last = i + 1
        plain = plain//text(last:last)
      end if
      i = last + 1
    end do
    ! this package writes all ends of lines as achar(10)
    do i = 1, len(plain)
      if (plain(i:i) == achar(13)) plain(i:i) = achar(10)
    end do
  end function without_escapes
end module asian_tests
