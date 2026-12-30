! From the bytes of a page to UTF-8 with achar(10) as the only end of line. Sources: encoding.spec.whatwg.org, and
! html.spec.whatwg.org/multipage/parsing.html#determining-the-character-encoding.
module html_charsets
  use html_asian_charsets, only: is_asian, from_asian
  use html_charset_table, only: one_byte_charsets, charset_codes, charset_labels, charset_names, charset_of_label, &
                                charset_windows_1252, charset_utf_8, charset_utf_16le, charset_utf_16be, charset_x_user_defined
  use html_letters, only: lower, blanks, add_code, make_room
  use html_prescan, only: prescan_charset
  implicit none
  private
  public :: choose_charset, decode_text, find_charset, charset_name, is_utf_8

  integer, parameter :: searched = 65536             ! bytes, for a meta element

contains

  ! Of a label such as latin1, in letters of any size and with blanks around it. 0 if it is none
  pure integer function find_charset(label) result(charset)
    character(len=*), intent(in) :: label
    integer :: first, last, at, i
    charset = 0
    first = verify(label, blanks)
    last = verify(label, blanks, back=.true.)
    if (first == 0) return
    if (scan(label(first:last), blanks) > 0) return
    at = index(charset_labels, ' '//lower(label(first:last))//' ')
    if (at == 0) return
    charset = charset_of_label(count([(charset_labels(i:i) == ' ', i=1, at)]))
  end function find_charset

  pure function charset_name(charset) result(name)
    integer, intent(in) :: charset
    character(len=16) :: name
    name = ''
    if (charset > 0 .and. 16*charset <= len(charset_names)) name = charset_names(16*charset - 15:16*charset)
  end function charset_name

  ! In this order: byte order mark, the charset that the HTTP header names, a meta element in the first bytes, UTF-8 if all bytes
  ! agree with it, windows-1252. A browser reads a page again if the meta element comes later than 1024 bytes
  pure integer function choose_charset(bytes, header) result(charset)
    character(len=*), intent(in) :: bytes, header    ! header: value of Content-Type, or empty
    character(len=3) :: mark
    character(len=32) :: label
    mark = bytes(1:min(3, len(bytes)))
    charset = charset_utf_8
    if (mark == achar(239)//achar(187)//achar(191)) return
    charset = charset_utf_16be
    if (mark(1:2) == achar(254)//achar(255)) return
    charset = charset_utf_16le
    if (mark(1:2) == achar(255)//achar(254)) return
    call label_in_header(header, label)
    charset = find_charset(label)
    if (charset > 0) return
    call prescan_charset(bytes(1:min(searched, len(bytes))), label)
    charset = find_charset(label)
    ! the meta element could not be read if this were true
    if (charset == charset_utf_16le .or. charset == charset_utf_16be) charset = charset_utf_8
    if (charset == charset_x_user_defined) charset = charset_windows_1252
    if (charset > 0) return
    charset = charset_windows_1252
    if (is_utf_8(bytes)) charset = charset_utf_8
  end function choose_charset

  pure subroutine label_in_header(header, label)
    character(len=*), intent(in) :: header
    character(len=*), intent(out) :: label
    integer :: at, last
    label = ''
    at = index(lower(header), 'charset=')
    if (at == 0) return
    at = at + 8
    if (at > len(header)) return
    if (scan(header(at:at), '"''') > 0) at = at + 1
    if (at > len(header)) return
    last = scan(header(at:), '"'';, ') + at - 2
    if (last < at - 1) last = len(header)
    label = header(at:last)
  end subroutine label_in_header

  pure logical function is_utf_8(bytes)
    character(len=*), intent(in) :: bytes
    integer :: at, code, length
    is_utf_8 = .false.
    at = 1
    do while (at <= len(bytes))
      if (iachar(bytes(at:at)) < 128) then
        at = at + 1
        cycle
      end if
      call read_utf_8(bytes, at, code, length)
      if (code < 0) return
      at = at + length
    end do
    is_utf_8 = .true.
  end function is_utf_8

  ! code = -1 for a wrong sequence, of which length bytes are replaced by one sign
  pure subroutine read_utf_8(bytes, at, code, length)
    character(len=*), intent(in) :: bytes
    integer, intent(in) :: at
    integer, intent(out) :: code, length
    integer :: first, needed, least, most, c, i, sum
    first = iachar(bytes(at:at))
    code = first
    length = 1
    if (first < 128) return
    code = -1
    if (first < 194 .or. first > 244) return
    needed = 1
    if (first >= 224) needed = 2
    if (first >= 240) needed = 3
    least = 128
    most = 191
    if (first == 224) least = 160
    if (first == 237) most = 159
    if (first == 240) least = 144
    if (first == 244) most = 143
    sum = iand(first, ishft(63, -needed))
    do i = 1, needed
      if (at + i > len(bytes)) return
      c = iachar(bytes(at + i:at + i))
      if (c < least .or. c > most) return
      least = 128
      most = 191
      sum = 64*sum + c - 128
      length = i + 1
    end do
    code = sum
  end subroutine read_utf_8

  ! is_known = .false.: no charset, or `replacement`, which stands for sets that no browser reads any more
  subroutine decode_text(bytes, charset, text, length, is_known)
    character(len=*), intent(in) :: bytes
    integer, intent(in) :: charset
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(out) :: length
    logical, intent(out) :: is_known
    length = 0
    is_known = .true.
    if (.not. allocated(text)) allocate (character(len=len(bytes) + 64) :: text)
    if (charset == charset_utf_8) then
      call from_utf_8(bytes, text, length)
    else if (charset == charset_utf_16le .or. charset == charset_utf_16be) then
      call from_utf_16(bytes, charset == charset_utf_16be, text, length)
    else if ((charset > 0 .and. charset <= one_byte_charsets) .or. charset == charset_x_user_defined) then
      call from_one_byte(bytes, charset, text, length)
    else if (is_asian(charset)) then
      call from_asian(bytes, charset, text, length)
    else
      is_known = .false.
    end if
  end subroutine decode_text

  subroutine from_utf_8(bytes, text, n)
    character(len=*), intent(in) :: bytes
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    integer :: at, code, length, next
    call make_room(text, n, len(bytes) + 64)
    at = 1
    if (index(bytes, achar(239)//achar(187)//achar(191)) == 1) at = 4
    do while (at <= len(bytes))
      next = plain_end(bytes, at)
      if (next >= at) then
        call make_room(text, n, next - at + 1)
        text(n + 1:n + next - at + 1) = bytes(at:next)
        n = n + next - at + 1
        at = next + 1
        cycle
      end if
      if (bytes(at:at) == achar(13)) then
        call add_end_of_line(bytes, at, text, n)
        cycle
      end if
      call read_utf_8(bytes, at, code, length)
      if (code < 0) then
        call add_code(text, n, 65533)
      else
        call make_room(text, n, length)
        text(n + 1:n + length) = bytes(at:at + length - 1)
        n = n + length
      end if
      at = at + length
    end do
  end subroutine from_utf_8

  pure integer function plain_end(bytes, at) result(last)        ! of the bytes from at on that stay as they are
    character(len=*), intent(in) :: bytes
    integer, intent(in) :: at
    integer :: c
    last = at - 1
    do while (last < len(bytes))
      c = iachar(bytes(last + 1:last + 1))
      if (c > 127 .or. c == 13) exit
      last = last + 1
    end do
  end function plain_end

  subroutine add_end_of_line(bytes, at, text, n)     ! for a carriage return, alone or before a line feed
    character(len=*), intent(in) :: bytes
    integer, intent(inout) :: at, n
    character(len=:), allocatable, intent(inout) :: text
    call add_code(text, n, 10)
    at = at + 1
    if (at <= len(bytes)) then
      if (bytes(at:at) == achar(10)) at = at + 1
    end if
  end subroutine add_end_of_line

  subroutine from_one_byte(bytes, charset, text, n)
    character(len=*), intent(in) :: bytes
    integer, intent(in) :: charset
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    integer :: at, c
    at = 1
    do while (at <= len(bytes))
      c = iachar(bytes(at:at))
      if (c == 13) then
        call add_end_of_line(bytes, at, text, n)
        cycle
      end if
      if (c > 127) then
        if (charset == charset_x_user_defined) then
          c = 63360 + c - 128
        else
          c = charset_codes(128*(charset - 1) + c - 127)
        end if
      end if
      call add_code(text, n, c)
      at = at + 1
    end do
  end subroutine from_one_byte

  subroutine from_utf_16(bytes, is_big, text, n)
    character(len=*), intent(in) :: bytes
    logical, intent(in) :: is_big
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    integer :: at, code, second
    logical :: was_return
    at = 1
    was_return = .false.
    do while (at < len(bytes))
      code = unit(at)
      at = at + 2
      if (at == 3 .and. code == 65279) cycle
      if (code >= 55296 .and. code < 56320) then
        second = 0
        if (at < len(bytes)) second = unit(at)
        if (second >= 56320 .and. second < 57344) then
          code = 65536 + 1024*(code - 55296) + second - 56320
          at = at + 2
        else
          code = 65533
        end if
      else if (code >= 56320 .and. code < 57344) then
        code = 65533
      end if
      if (code == 10 .and. was_return) then
        was_return = .false.
        cycle
      end if
      was_return = code == 13
      if (was_return) code = 10
      call add_code(text, n, code)
    end do
    if (at == len(bytes)) call add_code(text, n, 65533)          ! half a sign at the end

  contains

    pure integer function unit(k)
      integer, intent(in) :: k
      if (is_big) then
        unit = 256*iachar(bytes(k:k)) + iachar(bytes(k + 1:k + 1))
      else
        unit = iachar(bytes(k:k)) + 256*iachar(bytes(k + 1:k + 1))
      end if
    end function unit
  end subroutine from_utf_16
end module html_charsets
