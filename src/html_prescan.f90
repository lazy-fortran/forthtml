! The charset that a page names in a meta element or an XML declaration, read from its first bytes before they are decoded.
! Source: html.spec.whatwg.org/multipage/parsing.html#prescan-a-byte-stream-to-determine-its-encoding
module html_prescan
  use html_charset_table, only: charset_labels
  use html_letters, only: blanks, lower, is_letter, is_blank
  implicit none
  private
  public :: prescan_charset, charset_in_content

  integer, parameter :: longest = 256  ! of a name or a value, more is cut and then no label

contains

  pure subroutine prescan_charset(b, label)          ! label is empty if there is none
    character(len=*), intent(in) :: b
    character(len=*), intent(out) :: label
    character(len=longest) :: name, value
    integer :: at, last, c
    label = ''
    at = 1
    do while (at <= len(b))
      if (b(at:at) /= '<') then
        at = at + 1
        cycle
      end if
      if (starts(b, at, '<!--')) then
        last = index(b(at + 2:), '-->')
        if (last == 0) exit
        at = at + 2 + last + 2
      else if (starts(b, at, '<meta') .and. scan(part(b, at + 5), blanks//'/') > 0) then
        at = at + 5
        call read_meta(b, at, label)
        if (label /= '') return
      else if (is_letter(part(b, at + 1)) .or. (part(b, at + 1) == '/' .and. is_letter(part(b, at + 2)))) then
        c = scan(b(at:), blanks//'>')
        if (c == 0) exit
        at = at + c - 1
        do
          call read_attribute(b, at, name, value)
          if (name == '') exit
        end do
        at = at + 1
      else if (scan(part(b, at + 1), '!/?') > 0) then
        last = index(b(at:), '>')
        if (last == 0) exit
        at = at + last
      else
        at = at + 1
      end if
    end do
    call read_declaration(b, label)
  end subroutine prescan_charset

  pure character(len=1) function part(b, at)         ! achar(0) behind the end
    character(len=*), intent(in) :: b
    integer, intent(in) :: at
    part = achar(0)
    if (at <= len(b)) part = b(at:at)
  end function part

  pure logical function starts(b, at, with)
    character(len=*), intent(in) :: b, with
    integer, intent(in) :: at
    starts = .false.
    if (at + len(with) - 1 <= len(b)) starts = lower(b(at:at + len(with) - 1)) == with
  end function starts

  pure subroutine read_meta(b, at, label)
    character(len=*), intent(in) :: b
    integer, intent(inout) :: at
    character(len=*), intent(out) :: label
    character(len=longest) :: name, value, charset
    logical :: is_pragma, needs_pragma, has_charset, had_equiv, had_content
    label = ''
    charset = ''
    is_pragma = .false.
    needs_pragma = .false.
    has_charset = .false.
    had_equiv = .false.
    had_content = .false.
    do
      call read_attribute(b, at, name, value)
      if (at > len(b)) return          ! the element does not end within these bytes
      if (name == '') exit
      if (name == 'http-equiv' .and. .not. had_equiv) then
        had_equiv = .true.
        is_pragma = value == 'content-type'
      else if (name == 'content' .and. .not. had_content) then
        had_content = .true.
        if (has_charset) cycle
        call charset_in_content(trim(value), charset)
        has_charset = is_label(charset)
        needs_pragma = has_charset
      else if (name == 'charset' .and. .not. (has_charset .and. .not. needs_pragma)) then
        charset = value
        has_charset = .true.
        needs_pragma = .false.
      end if
    end do
    if (.not. has_charset) return
    if (needs_pragma .and. .not. is_pragma) return
    if (is_label(charset)) label = charset
  end subroutine read_meta

  pure logical function is_label(text)
    character(len=*), intent(in) :: text
    integer :: first, last
    is_label = .false.
    first = verify(text, blanks)
    last = verify(text, blanks, back=.true.)
    if (first == 0) return
    if (scan(text(first:last), blanks) > 0) return
    is_label = index(charset_labels, ' '//text(first:last)//' ') > 0
  end function is_label

  pure subroutine charset_in_content(content, label) ! of a value such as text/html; charset=utf-8
    character(len=*), intent(in) :: content
    character(len=*), intent(out) :: label
    integer :: at, next, last
    label = ''
    at = 1
    do
      if (at > len(content)) return
      next = index(content(at:), 'charset')
      if (next == 0) return
      at = at + next + 6
      do while (is_blank(part(content, at)))
        at = at + 1
      end do
      if (part(content, at) == '=') exit
    end do
    at = at + 1
    do while (is_blank(part(content, at)))
      at = at + 1
    end do
    if (at > len(content)) return
    if (scan(content(at:at), '"''') > 0) then
      last = index(content(at + 1:), content(at:at))
      if (last > 0) label = content(at + 1:at + last - 1)
      return
    end if
    last = scan(content(at:), blanks//';')
    if (last == 0) last = len(content) - at + 2
    label = content(at:at + last - 2)
  end subroutine charset_in_content

  ! Name and value in small letters. An empty name: none is left, and at is the closing > or behind the end
  pure subroutine read_attribute(b, at, name, value)
    character(len=*), intent(in) :: b
    integer, intent(inout) :: at
    character(len=longest), intent(out) :: name, value
    character(len=1) :: c, quote
    integer :: n
    name = ''
    value = ''
    do while (is_blank(part(b, at)) .or. part(b, at) == '/')
      at = at + 1
    end do
    if (part(b, at) == '>' .or. at > len(b)) return
    n = 0
    do
      c = part(b, at)
      if (at > len(b)) return
      if (c == '=' .and. n > 0) exit
      if (is_blank(c)) then
        do while (is_blank(part(b, at)))
          at = at + 1
        end do
        if (part(b, at) /= '=') return
        exit
      end if
      if (c == '/' .or. c == '>') return
      call put(name, n, c)
      at = at + 1
    end do
    at = at + 1
    do while (is_blank(part(b, at)))
      at = at + 1
    end do
    n = 0
    quote = part(b, at)
    if (quote == '"' .or. quote == '''') then
      do
        at = at + 1
        if (at > len(b)) return
        if (b(at:at) == quote) exit
        call put(value, n, b(at:at))
      end do
      at = at + 1
      return
    end if
    do while (at <= len(b))
      if (is_blank(b(at:at)) .or. b(at:at) == '>') return
      call put(value, n, b(at:at))
      at = at + 1
    end do
  end subroutine read_attribute

  pure subroutine put(text, n, c)
    character(len=longest), intent(inout) :: text
    integer, intent(inout) :: n
    character(len=1), intent(in) :: c
    n = n + 1
    if (n > longest) return
    text(n:n) = lower(c)
    if (c == ' ') text(n:n) = achar(9)               ! so that blanks at the end count
  end subroutine put

  pure subroutine read_declaration(b, label)         ! <?xml version="1.0" encoding="latin1"?>
    character(len=*), intent(in) :: b
    character(len=*), intent(out) :: label
    integer :: last, at, close
    label = ''
    if (index(b, '<?xml') /= 1) return
    last = index(b, '>')
    if (last == 0) return
    at = index(b(1:last), 'encoding')
    if (at == 0) return
    at = at + 8
    do while (at < last .and. iachar(part(b, at)) <= 32)
      at = at + 1
    end do
    if (part(b, at) /= '=') return
    at = at + 1
    do while (at < last .and. iachar(part(b, at)) <= 32)
      at = at + 1
    end do
    if (scan(b(at:at), '"''') == 0) return
    close = index(b(at + 1:last), b(at:at))
    if (close > 1) label = b(at + 1:at + close - 1)
  end subroutine read_declaration
end module html_prescan
