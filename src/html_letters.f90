! Signs and growing texts, for all modules of this library
module html_letters
  implicit none
  private
  public :: blanks, lower, lower_letter, is_letter, is_digit, is_blank, add_code, add_text, make_room, is_same, hex_value, &
            sign_at, starts, is_tag_of, is_markup

  character(len=5), parameter :: blanks = ' '//achar(9)//achar(10)//achar(12)//achar(13)

contains

  pure function lower(text)            ! only the 26 letters of ASCII, as the standards want
    character(len=*), intent(in) :: text
    character(len=len(text)) :: lower
    integer :: i
    do i = 1, len(text)
      lower(i:i) = lower_letter(text(i:i))
    end do
  end function lower

  elemental character(len=1) function lower_letter(c)
    character(len=1), intent(in) :: c
    lower_letter = c
    if (c >= 'A' .and. c <= 'Z') lower_letter = achar(iachar(c) + 32)
  end function lower_letter

  elemental logical function is_letter(c)
    character(len=1), intent(in) :: c
    is_letter = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z')
  end function is_letter

  elemental logical function is_digit(c)
    character(len=1), intent(in) :: c
    is_digit = c >= '0' .and. c <= '9'
  end function is_digit

  elemental logical function is_blank(c)
    character(len=1), intent(in) :: c
    is_blank = c == ' ' .or. (c >= achar(9) .and. c <= achar(13) .and. c /= achar(11))
  end function is_blank

  elemental integer function hex_value(c)            ! -1 for anything but a digit
    character(len=1), intent(in) :: c
    hex_value = -1
    if (is_digit(c)) hex_value = iachar(c) - 48
    if (c >= 'a' .and. c <= 'f') hex_value = iachar(c) - 87
    if (c >= 'A' .and. c <= 'F') hex_value = iachar(c) - 55
  end function hex_value

  pure logical function is_same(a, b)  ! without the blanks that Fortran adds to the shorter one
    character(len=*), intent(in) :: a, b
    is_same = len(a) == len(b)
    if (is_same) is_same = a == b
  end function is_same

  subroutine make_room(text, n, more)  ! for more bytes behind the first n
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(in) :: n, more
    character(len=:), allocatable :: larger
    if (.not. allocated(text)) then
      allocate (character(len=max(64, more)) :: text)
      return
    end if
    if (n + more <= len(text)) return
    allocate (character(len=max(2*len(text), n + more)) :: larger)
    larger(1:n) = text(1:n)
    call move_alloc(larger, text)
  end subroutine make_room

  subroutine add_text(text, n, more)
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    character(len=*), intent(in) :: more
    call make_room(text, n, len(more))
    text(n + 1:n + len(more)) = more
    n = n + len(more)
  end subroutine add_text

  subroutine add_code(text, n, code)   ! the sign with this number as UTF-8
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    integer, intent(in) :: code
    call make_room(text, n, 4)
    if (code < 128) then
      text(n + 1:n + 1) = achar(code)
      n = n + 1
    else if (code < 2048) then
      text(n + 1:n + 2) = achar(192 + code/64)//tail(code)
      n = n + 2
    else if (code < 65536) then
      text(n + 1:n + 3) = achar(224 + code/4096)//tail(code/64)//tail(code)
      n = n + 3
    else
      text(n + 1:n + 4) = achar(240 + code/262144)//tail(code/4096)//tail(code/64)//tail(code)
      n = n + 4
    end if

  contains

    pure character(len=1) function tail(k)
      integer, intent(in) :: k
      tail = achar(128 + iand(k, 63))
    end function tail
  end subroutine add_code

  pure character(len=1) function sign_at(page, at)   ! achar(0) behind the end
    character(len=*), intent(in) :: page
    integer, intent(in) :: at
    sign_at = achar(0)
    if (at <= len(page)) sign_at = page(at:at)
  end function sign_at

  pure logical function starts(page, at, with)       ! with is in small letters
    character(len=*), intent(in) :: page, with
    integer, intent(in) :: at
    starts = .false.
    if (at + len(with) - 1 <= len(page)) starts = lower(page(at:at + len(with) - 1)) == with
  end function starts

  pure logical function is_tag_of(page, at, opening, name)       ! such as </title with a sign behind that ends the name
    character(len=*), intent(in) :: page, opening, name
    integer, intent(in) :: at
    character(len=1) :: c
    integer :: next
    is_tag_of = .false.
    if (.not. starts(page, at, opening)) return
    if (.not. starts(page, at + len(opening), name)) return
    next = at + len(opening) + len(name)
    if (next > len(page)) return
    c = page(next:next)
    is_tag_of = is_blank(c) .or. c == '/' .or. c == '>'
  end function is_tag_of

  pure logical function is_markup(page, at)          ! or only a sign <
    character(len=*), intent(in) :: page
    integer, intent(in) :: at
    character(len=1) :: c
    c = sign_at(page, at + 1)
    is_markup = is_letter(c) .or. c == '!' .or. c == '?' .or. (c == '/' .and. at + 1 < len(page))
  end function is_markup
end module html_letters
