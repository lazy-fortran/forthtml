! Code of programs as HTML with coloured comments, texts, numbers and words of the language. Only elements are put around the code:
! its text stays the same. Code of an unknown language is only escaped
!   call colour_code(name, code, out)
! A page needs code_style among its styles, in which --code-... may be replaced
module code_colours
  use code_languages
  use html_writing, only: add, add_escaped, html_text
  implicit none
  private
  public :: colour_code, code_style

  character(len=*), parameter :: code_style = &
    '.code-c{color:light-dark(#5b636d,#a5adb6);font-style:italic}.code-s{color:light-dark(#0a6640,#8fd6a5)}'// &
    '.code-n{color:light-dark(#8f4200,#f2b880)}.code-k{color:light-dark(#7130a8,#cda8f8)}'// &
    '.code-i{color:light-dark(#0a6640,#8fd6a5)}.code-d{color:light-dark(#b3261e,#ffb4ab)}'

  character(len=1), parameter :: nl = new_line('a')
  character(len=*), parameter :: digits = '0123456789'

contains

  subroutine colour_code(name, code, out)
    character(len=*), intent(in) :: name, code
    type(html_text), intent(inout) :: out
    type(code_language) :: language
    call find_language(name, language)
    select case (language%kind)
    case (is_unknown)
      call add_escaped(out, code)
    case (is_difference)
      call colour_difference(code, out)
    case (is_markup)
      call colour_markup(code, out)
    case default
      if (is_session(code, language)) then
        call colour_session(code, language, out)
      else
        call colour_program(code, language, out)
      end if
    end select
  end subroutine colour_code

  subroutine add_span(out, class, text)
    type(html_text), intent(inout) :: out
    character(len=1), intent(in) :: class
    character(len=*), intent(in) :: text
    call add(out, '<span class="code-'//class//'">')
    call add_escaped(out, text)
    call add(out, '</span>')
  end subroutine add_span

  subroutine colour_program(code, l, out)
    character(len=*), intent(in) :: code
    type(code_language), intent(in) :: l
    type(html_text), intent(inout) :: out
    character(len=1) :: class
    integer :: at, from, behind
    at = 1
    from = 1
    do while (at <= len(code))
      call read_piece(code, at, l, class, behind)
      if (class /= ' ') then
        call add_escaped(out, code(from:at - 1))
        call add_span(out, class, code(at:behind - 1))
        from = behind
      end if
      at = behind
    end do
    call add_escaped(out, code(from:))
  end subroutine colour_program

  subroutine read_piece(code, at, l, class, behind)  ! from at to behind - 1, a blank class: without a colour
    character(len=*), intent(in) :: code
    integer, intent(in) :: at
    type(code_language), intent(in) :: l
    character(len=1), intent(out) :: class
    integer, intent(out) :: behind
    character(len=1) :: sign
    sign = code(at:at)
    class = ' '
    behind = at + 1
    if (sign == ' ' .or. sign == nl) return
    if (begins_comment(code, at, l)) then
      class = 'c'
      behind = end_of_line(code, at)
    else if (l%opening /= '' .and. begins(code, at, trim(l%opening))) then
      class = 'c'
      behind = end_of_comment(code, at, l)
    else if (scan(sign, trim(l%quotes)) > 0) then
      behind = end_of_text(code, at, l)
      if (behind > at + 1) class = 's'
      if (class == 's' .and. l%kind == is_settings) call look_for_colon(code, behind, class)
    else if (scan(sign, digits) > 0 .or. (l%kind == is_style .and. sign == '#')) then
      call read_number(code, at, l, class, behind)
    else if (is_letter(sign)) then
      call read_word(code, at, l, class, behind)
    else if ((sign == '#' .and. l%has_directives) .or. (sign == '@' .and. (l%has_marks .or. l%kind == is_style))) then
      behind = end_of_word(code, at + 1)
      if (behind > at + 1) class = 'k'
    else if (sign == '[' .and. l%kind == is_settings .and. l%line(1:1) == '#' .and. is_line_start(code, at)) then
      behind = end_of_line(code, at)
      if (index(code(at:behind - 1), ']') > 0) behind = at + index(code(at:behind - 1), ']')
      class = 'k'
    end if
  end subroutine read_piece

  pure logical function begins(code, at, sign)
    character(len=*), intent(in) :: code, sign
    integer, intent(in) :: at
    begins = .false.
    if (at + len(sign) - 1 <= len(code)) begins = code(at:at + len(sign) - 1) == sign
  end function begins

  pure logical function begins_comment(code, at, l)
    character(len=*), intent(in) :: code
    integer, intent(in) :: at
    type(code_language), intent(in) :: l
    begins_comment = .false.
    if (l%line /= '') begins_comment = begins(code, at, trim(l%line))
    if (l%line2 /= '' .and. .not. begins_comment) begins_comment = begins(code, at, trim(l%line2))
    if (.not. begins_comment .or. at == 1) return
    if (l%needs_gap) begins_comment = scan(code(at - 1:at - 1), ' ;'//nl//achar(9)) > 0
    if (l%line == '%') begins_comment = code(at - 1:at - 1) /= '\'
  end function begins_comment

  pure integer function end_of_line(code, at)        ! place of the end of the line, or behind the code
    character(len=*), intent(in) :: code
    integer, intent(in) :: at
    end_of_line = index(code(at:), nl)
    if (end_of_line == 0) end_of_line = len(code) - at + 2
    end_of_line = at + end_of_line - 1
  end function end_of_line

  pure logical function is_line_start(code, at)
    character(len=*), intent(in) :: code
    integer, intent(in) :: at
    integer :: i
    is_line_start = .true.
    do i = at - 1, max(1, at - 40), -1
      if (code(i:i) == nl) return
      if (scan(code(i:i), ' -'//achar(9)) == 0) is_line_start = .false.
      if (.not. is_line_start) return
    end do
  end function is_line_start

  pure integer function end_of_comment(code, at, l) result(behind)
    character(len=*), intent(in) :: code
    integer, intent(in) :: at
    type(code_language), intent(in) :: l
    integer :: depth, next
    depth = 1
    behind = at + len_trim(l%opening)
    do while (depth > 0 .and. behind <= len(code))
      if (begins(code, behind, trim(l%closing))) then
        depth = depth - 1
        behind = behind + len_trim(l%closing)
      else if (l%has_nested .and. begins(code, behind, trim(l%opening))) then
        depth = depth + 1
        behind = behind + len_trim(l%opening)
      else
        next = scan(code(behind + 1:), l%closing(1:1)//l%opening(1:1))
        if (next == 0) next = len(code) - behind + 1
        behind = behind + next
      end if
    end do
  end function end_of_comment

  pure integer function end_of_text(code, at, l) result(behind)  ! at + 1: the sign does not begin a text
    character(len=*), intent(in) :: code
    integer, intent(in) :: at
    type(code_language), intent(in) :: l
    character(len=1) :: quote
    integer :: next
    logical :: is_triple, is_long
    quote = code(at:at)
    behind = at + 1
    if (quote == '''' .and. l%has_lifetimes) then
      if (.not. is_quote(code, at, l)) return
    end if
    is_triple = l%has_triple .and. begins(code, at, repeat(quote, 3))
    is_long = is_triple .or. scan(quote, trim(l%long_quotes)) > 0
    if (is_triple) behind = at + 3
    do while (behind <= len(code))
      next = scan(code(behind:), quote//'\'//nl)
      if (next == 0) next = len(code) - behind + 2
      behind = min(len(code) + 1, behind + next - 1)
      if (behind > len(code)) return
      if (code(behind:behind) == '\') then
        behind = behind + merge(2, 1, l%has_escapes)
      else if (code(behind:behind) == nl) then
        if (.not. is_long) return
        behind = behind + 1
      else if (is_triple .and. .not. begins(code, behind, repeat(quote, 3))) then
        behind = behind + 1
      else
        behind = behind + merge(3, 1, is_triple)
        return
      end if
    end do
    behind = min(behind, len(code) + 1)
  end function end_of_text

  pure logical function is_quote(code, at, l)        ! and not a lifetime of Rust or the transpose of a matrix
    character(len=*), intent(in) :: code
    integer, intent(in) :: at
    type(code_language), intent(in) :: l
    integer :: length
    if (l%line == '%' .or. l%line == '#') then
      is_quote = at == 1
      if (at > 1) is_quote = .not. (is_letter(code(at - 1:at - 1)) .or. scan(code(at - 1:at - 1), digits//')]}.''') > 0)
      return
    end if
    is_quote = .false.
    if (at + 2 > len(code)) return
    if (code(at + 1:at + 1) == '\') is_quote = .true.
    length = 1
    if (iachar(code(at + 1:at + 1)) >= 192) length = 2
    if (iachar(code(at + 1:at + 1)) >= 224) length = 3
    if (iachar(code(at + 1:at + 1)) >= 240) length = 4
    if (at + 1 + length <= len(code)) is_quote = is_quote .or. code(at + 1 + length:at + 1 + length) == ''''
  end function is_quote

  subroutine look_for_colon(code, behind, class)     ! the name of a field
    character(len=*), intent(in) :: code
    integer, intent(in) :: behind
    character(len=1), intent(inout) :: class
    integer :: at
    at = behind
    do while (at < len(code) .and. at < behind + 20)
      if (code(at:at) /= ' ') exit
      at = at + 1
    end do
    if (at > len(code)) return
    if (scan(code(at:at), ':=') > 0) class = 'k'
  end subroutine look_for_colon

  pure logical function is_letter(sign)
    character(len=1), intent(in) :: sign
    is_letter = (sign >= 'a' .and. sign <= 'z') .or. (sign >= 'A' .and. sign <= 'Z') .or. sign == '_' .or. iachar(sign) > 127 &
                .or. iachar(sign) < 0
  end function is_letter

  pure integer function end_of_word(code, at) result(behind)
    character(len=*), intent(in) :: code
    integer, intent(in) :: at
    behind = at
    do while (behind <= len(code))
      if (.not. (is_letter(code(behind:behind)) .or. scan(code(behind:behind), digits) > 0)) return
      behind = behind + 1
    end do
  end function end_of_word

  subroutine read_word(code, at, l, class, behind)
    character(len=*), intent(in) :: code
    integer, intent(in) :: at
    type(code_language), intent(in) :: l
    character(len=1), intent(out) :: class
    integer, intent(out) :: behind
    character(len=:), allocatable :: word
    character(len=1) :: next
    integer :: i
    class = ' '
    behind = end_of_word(code, at)
    if (l%line == '--' .and. l%has_lifetimes) then   ! names such as foldl'
      do while (begins(code, behind, ''''))
        behind = behind + 1
      end do
    end if
    if (l%kind == is_style) behind = end_of_name(code, behind)
    next = ' '
    if (behind <= len(code)) next = code(behind:behind)
    if (l%kind == is_settings .and. l%line(1:1) == '#' .and. is_line_start(code, at)) then
      call read_field(code, at, class, behind)
      if (class == 'k') return
    else if (l%kind == is_style) then
      if (next == ':' .and. is_line_start(code, at)) class = 'k'
      return
    else if (scan(next, '"''') > 0 .and. behind - at <= 2 .and. l%has_triple .and. l%line == '#') then
      if (verify(code(at:behind - 1), 'rbfuRBFUvLsx') == 0) then
        behind = end_of_text(code, behind, l)        ! r"text"
        class = 's'
        return
      end if
    end if
    if (behind - at > 20) return
    word = code(at:behind - 1)
    if (at > 1 .and. .not. l%ignores_case) then      ! a part of something is no word of the language
      if (code(at - 1:at - 1) == '.' .or. (code(at - 1:at - 1) == '-' .and. l%needs_gap) .or. code(at - 1:at - 1) == '$') return
    end if
    if (l%ignores_case) then
      do i = 1, len(word)
        if (word(i:i) >= 'A' .and. word(i:i) <= 'Z') word(i:i) = achar(iachar(word(i:i)) + 32)
      end do
    end if
    if (next == '%' .or. (l%needs_gap .and. scan(next, '-/.=') > 0)) return
    if (has_word(l%words, word)) class = 'k'
  end subroutine read_word

  pure integer function end_of_name(code, at) result(behind)     ! with -
    character(len=*), intent(in) :: code
    integer, intent(in) :: at
    behind = at
    do while (begins(code, behind, '-'))
      behind = end_of_word(code, behind + 1)
    end do
  end function end_of_name

  subroutine read_field(code, at, class, behind)     ! name: value or name = value at the start of a line
    character(len=*), intent(in) :: code
    integer, intent(in) :: at
    character(len=1), intent(inout) :: class
    integer, intent(inout) :: behind
    integer :: length, sign
    length = verify(code(at:min(len(code), at + 80)), 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_-./'//digits) - 1
    if (length < 1) return
    sign = at + length
    do while (sign < len(code) .and. code(sign:sign) == ' ')
      sign = sign + 1
    end do
    if (code(sign:sign) == ':') then
      if (sign < len(code)) then
        if (scan(code(sign + 1:sign + 1), ' '//nl) == 0) return
      end if
    else if (code(sign:sign) /= '=') then
      return
    end if
    class = 'k'
    behind = at + length
  end subroutine read_field

  subroutine read_number(code, at, l, class, behind)
    character(len=*), intent(in) :: code
    integer, intent(in) :: at
    type(code_language), intent(in) :: l
    character(len=1), intent(out) :: class
    integer, intent(out) :: behind
    character(len=1) :: next
    class = 'n'
    if (code(at:at) == '#') then                     ! a colour
      behind = end_of_word(code, at + 1)
      if (verify(code(at + 1:behind - 1), digits//'abcdefABCDEF') > 0 .or. all(behind - at - 1 /= [3, 4, 6, 8])) class = ' '
      return
    end if
    behind = at
    do while (behind <= len(code))
      behind = end_of_word(code, behind)
      if (behind >= len(code)) exit
      next = code(behind + 1:behind + 1)
      select case (code(behind:behind))
      case ('.')
        if (next == '.' .or. (is_letter(next) .and. scan(next, 'eEdDfF') == 0)) exit
        if (index(code(at:behind - 1), '.') > 0 .and. scan(next, digits) == 0) exit
      case ('+', '-')
        if (scan(code(behind - 1:behind - 1), 'eEdD') == 0 .or. scan(next, digits) == 0) exit
        if (begins(code, at, '0x')) exit
      case ('''')
        if (scan(next, digits) == 0 .or. l%opening /= '/*') exit
      case ('%')
        if (l%kind == is_style) behind = behind + 1
        exit
      case default
        exit
      end select
      behind = behind + 1
    end do
  end subroutine read_number

  ! Recorded sessions, in which the lines of a person begin with a sign such as $

  pure logical function is_session(code, l)
    character(len=*), intent(in) :: code
    type(code_language), intent(in) :: l
    integer :: first
    is_session = .false.
    if (l%prompt == '') return
    first = max(1, verify(code, ' '//nl))
    is_session = begins(code, first, trim(l%prompt)//merge(' ', 'a', l%prompt /= 'juli'))
    if (l%prompt == '$') is_session = is_session .or. index(code, nl//'$ ') > 0
    if (l%prompt == '>>>') is_session = is_session .or. index(code, nl//'>>> ') > 0
  end function is_session

  subroutine colour_session(code, l, out)
    character(len=*), intent(in) :: code
    type(code_language), intent(in) :: l
    type(html_text), intent(inout) :: out
    integer :: at, behind, sign
    logical :: goes_on
    goes_on = .false.
    at = 1
    do while (at <= len(code))
      behind = min(len(code), end_of_line(code, at))
      call find_prompt(code(at:behind), l, goes_on, sign)
      if (sign > 0) then
        call add_span(out, 'c', code(at:at + sign - 1))
        call colour_program(code(at + sign:behind), l, out)
        goes_on = l%prompt == '>>>' .or. index(code(at:behind), '\'//nl) > 0
      else if (goes_on .and. l%prompt == '$') then
        call colour_program(code(at:behind), l, out)
        goes_on = index(code(at:behind), '\'//nl) > 0
      else
        call add_escaped(out, code(at:behind))
        goes_on = .false.
      end if
      at = behind + 1
    end do
  end subroutine colour_session

  pure subroutine find_prompt(line, l, goes_on, length)          ! length: of the sign, 0: the line is an answer
    character(len=*), intent(in) :: line
    type(code_language), intent(in) :: l
    logical, intent(in) :: goes_on
    integer, intent(out) :: length
    integer :: first
    length = 0
    first = verify(line, ' ')
    if (first == 0) return
    if (l%prompt == 'juli') then
      if (begins(line, first, 'julia>')) length = first + 5
    else if (begins(line, first, trim(l%prompt)//' ')) then
      length = first + len_trim(l%prompt) - 1
    else if (goes_on .and. l%prompt == '>>>' .and. begins(line, first, '...')) then
      length = first + 2
    end if
  end subroutine find_prompt

  subroutine colour_difference(code, out)
    character(len=*), intent(in) :: code
    type(html_text), intent(inout) :: out
    integer :: at, last
    character(len=1) :: class
    at = 1
    do while (at <= len(code))
      last = end_of_line(code, at) - 1
      class = ' '
      if (begins(code, at, '+')) class = 'i'
      if (begins(code, at, '-')) class = 'd'
      if (begins(code, at, '@@')) class = 'k'
      if (begins(code, at, '+++ ') .or. begins(code, at, '--- ') .or. begins(code, at, 'diff ') .or. &
          begins(code, at, 'index ')) class = 'c'
      if (class /= ' ') call add_span(out, class, code(at:last))
      if (class == ' ') call add_escaped(out, code(at:last))
      if (last < len(code)) call add(out, nl)
      at = last + 2
    end do
  end subroutine colour_difference

  subroutine colour_markup(code, out)
    character(len=*), intent(in) :: code
    type(html_text), intent(inout) :: out
    type(code_language) :: l
    character(len=1) :: class
    integer :: at, behind
    logical :: is_inside               ! a tag
    l%opening = ''
    is_inside = .false.
    at = 1
    do while (at <= len(code))
      class = ' '
      if (begins(code, at, '<!--')) then
        behind = index(code(at:), '-->') + at + 2
        if (behind == at + 2) behind = len(code) + 1
        class = 'c'
      else if (is_inside .and. scan(code(at:at), '"''') > 0) then
        l%long_quotes = '"'''
        l%has_escapes = .false.
        behind = end_of_text(code, at, l)
        class = 's'
      else if (code(at:at) == '<' .and. .not. is_inside) then
        behind = at + 1
        if (behind <= len(code)) then
          if (scan(code(behind:behind), '/!?') > 0) behind = behind + 1
        end if
        call add_escaped(out, code(at:min(len(code), behind - 1)))
        at = behind
        behind = end_of_name(code, end_of_word(code, at))
        is_inside = behind > at
        class = 'k'
      else
        is_inside = is_inside .and. code(at:at) /= '>'
        behind = scan(code(at + 1:), merge('>"''', '<  ', is_inside))
        if (behind == 0) behind = len(code) - at + 1
        behind = at + behind
      end if
      if (class /= ' ' .and. behind > at) call add_span(out, class, code(at:behind - 1))
      if (class == ' ') call add_escaped(out, code(at:behind - 1))
      at = behind
    end do
  end subroutine colour_markup
end module code_colours
