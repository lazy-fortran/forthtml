! The signs and commands of a formula in TeX, one after the other
module tex_tokens
  implicit none
  private
  public :: tex_reader, start_reading, advance, refuse, token, is_token, skip_word, is_utf8, face_of
  public :: at_end, a_command, a_character

  enum, bind(c)
    enumerator :: at_end = 0, a_command, a_character
  end enum

  type :: tex_reader
    integer :: kind = at_end
    integer :: first = 1, last = 0           ! the token, for a command without its backslash
    integer :: behind = 1                    ! where the next one is looked for
    integer :: ended = 1                     ! place directly behind the token before
    integer :: depth = 0
    integer :: style = 0                     ! 0 display, 1 in a line, 2 script, 3 script of a script
    integer :: alphabet = 0
    logical :: is_heavy = .false.
    logical :: is_in_grid = .false.
    logical :: is_right = .true.
  end type tex_reader

contains

  subroutine start_reading(r, tex, style)
    type(tex_reader), intent(out) :: r
    character(len=*), intent(in) :: tex
    integer, intent(in) :: style
    r%style = style
    call advance(r, tex)
  end subroutine start_reading

  subroutine advance(r, tex)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    integer :: at, length
    at = r%behind
    r%ended = at
    do while (at <= len(tex))                ! blanks and comments
      if (tex(at:at) == '%') then
        length = index(tex(at:), new_line('a'))
        if (length == 0) length = len(tex) - at + 1
        at = at + length
      else if (iachar(tex(at:at)) <= 32 .or. iachar(tex(at:at)) == 127) then
        at = at + 1
      else
        exit
      end if
    end do
    r%first = at
    r%last = at - 1
    r%behind = at
    r%kind = at_end
    if (at > len(tex) .or. .not. r%is_right) return
    if (tex(at:at) == '\' .and. at < len(tex)) then
      r%kind = a_command
      r%first = at + 1
      length = verify(tex(at + 1:), 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ') - 1
      if (length < 0) length = len(tex) - at
      if (length == 0) length = letter_length(tex, at + 1)
    else
      r%kind = a_character
      length = letter_length(tex, at)
    end if
    r%last = r%first + length - 1
    r%behind = r%last + 1
    if (length == 0) call refuse(r)
  end subroutine advance

  subroutine refuse(r)                               ! this is no formula that can be read. All that waits for a token ends
    type(tex_reader), intent(inout) :: r
    r%is_right = .false.
    r%kind = at_end
  end subroutine refuse

  pure function token(r, tex)                        ! a command with its backslash, so that it is never taken for a sign
    type(tex_reader), intent(in) :: r
    character(len=*), intent(in) :: tex
    character(len=r%last - merge(r%first - 1, r%first, r%kind == a_command) + 1) :: token
    token = tex(merge(r%first - 1, r%first, r%kind == a_command):r%last)
  end function token

  pure logical function is_token(r, tex, text)
    type(tex_reader), intent(in) :: r
    character(len=*), intent(in) :: tex, text
    is_token = .false.
    if (r%kind == at_end) return
    if (r%last - r%first + 1 /= len(text) - merge(1, 0, r%kind == a_command)) return
    is_token = token(r, tex) == text
  end function is_token

  ! {word} or [word] or a single token, as it is written: behind it stands the next token
  subroutine skip_word(r, tex, first, last)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    integer, intent(out) :: first, last
    character(len=1) :: closing
    integer :: at, depth
    first = r%first
    last = r%last
    if (.not. (is_token(r, tex, '{') .or. is_token(r, tex, '['))) then
      if (r%kind == at_end) call refuse(r)
      call advance(r, tex)
      return
    end if
    closing = merge('}', ']', is_token(r, tex, '{'))
    first = r%last + 1
    depth = 0
    at = first
    do
      if (at > len(tex)) then
        call refuse(r)
        return
      end if
      if (depth == 0 .and. tex(at:at) == closing) exit
      if (tex(at:at) == '{') depth = depth + 1
      if (tex(at:at) == '}') depth = depth - 1
      if (tex(at:at) == '\') at = at + 1
      at = at + 1
    end do
    last = at - 1
    r%behind = at + 1
    call advance(r, tex)
  end subroutine skip_word

  pure logical function is_utf8(text)
    character(len=*), intent(in) :: text
    integer :: at, n
    is_utf8 = .false.
    at = 1
    do while (at <= len(text))
      n = 1
      if (iachar(text(at:at)) > 127) n = letter_length(text, at)
      if (n == 0) return
      at = at + n
    end do
    is_utf8 = .true.
  end function is_utf8

  pure integer function letter_length(text, at) result(n)        ! bytes of the letter in UTF-8, 0: it is none
    character(len=*), intent(in) :: text
    integer, intent(in) :: at
    integer :: i, low, high
    low = 128                          ! bounds of the second byte: unicode.org, table 3-7
    high = 191
    n = 0
    select case (ichar(text(at:at)))
    case (0:127)
      n = 1
    case (194:223)
      n = 2
    case (224:239)
      n = 3
      if (ichar(text(at:at)) == 224) low = 160
      if (ichar(text(at:at)) == 237) high = 159
    case (240:244)
      n = 4
      if (ichar(text(at:at)) == 240) low = 144
      if (ichar(text(at:at)) == 244) high = 143
    end select
    if (at + n - 1 > len(text)) n = 0
    do i = at + 1, at + n - 1
      if (ichar(text(i:i)) < low .or. ichar(text(i:i)) > high) n = 0
      if (n == 0) return
      low = 128
      high = 191
    end do
  end function letter_length

  pure integer function face_of(name) result(face)   ! -1: no command for words
    character(len=*), intent(in) :: name
    select case (name)
    case ('text', 'textrm', 'textnormal', 'textup', 'mbox', 'hbox', 'fbox', 'textsc', 'textmd', 'mathrm', 'rm', 'operatorname', &
          'sout')
      face = 0
    case ('textbf', 'mathbf')
      face = 1
    case ('textit', 'emph', 'textsl')
      face = 2
    case ('texttt')
      face = 3
    case ('textsf', 'sans')
      face = 4
    case default
      face = -1
    end select
  end function face_of
end module tex_tokens
