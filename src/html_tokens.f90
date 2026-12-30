! A page in UTF-8 as a row of tokens. Source: html.spec.whatwg.org/multipage/parsing.html#tokenization
! The signs of a token lie in t%text, its parts are given by their first and last place there. The text between two tags is one
! token, however it is written.
module html_tokens
  use html_letters, only: lower_letter, is_letter, is_digit, is_blank, make_room, add_text, is_same, blanks, sign_at, starts, &
                          is_tag_of, is_markup
  use html_references, only: add_reference
  use html_doctypes, only: read_doctype
  use html_tags, only: find_tag
  implicit none
  private
  public :: tokenizer, html_attribute, start_tokens, next_token, find_tag, most_attributes
  public :: text_token, start_token, end_token, comment_token, doctype_token, instruction_token, last_token
  public :: in_data, in_rcdata, in_rawtext, in_script, in_plaintext, in_cdata

  integer, parameter :: text_token = 1, start_token = 2, end_token = 3, comment_token = 4, doctype_token = 5, &
                        instruction_token = 6, last_token = 7
  integer, parameter :: in_data = 1, in_rcdata = 2, in_rawtext = 3, in_script = 4, in_plaintext = 5, in_cdata = 6
  integer, parameter :: most_attributes = 256        ! of an element, further ones are dropped
  character(len=3), parameter :: unknown_sign = achar(239)//achar(191)//achar(189)

  type :: html_attribute
    integer :: first = 1, last = 0                   ! the name
    integer :: from = 1, to = 0                      ! the value
    integer :: space = 0                             ! namespace, see html_trees
  end type html_attribute

  type :: tokenizer
    integer :: at = 1                                ! next byte of the page
    integer :: state = in_data
    logical :: allows_cdata = .false.                ! inside of SVG and MathML
    character(len=:), allocatable :: text
    integer :: n = 0                                 ! bytes in it
    integer :: kind = 0, tag = 0                     ! tag 0: a name that is not in tag_names
    integer :: first = 1, last = 0                   ! name of a tag, or the whole text of a text, comment or instruction
    integer :: system(2) = 0, public(2) = 0          ! first and last place, 0 if they are missing. public is the target of
    logical :: is_closed = .false., is_quirky = .false.                                                      ! an instruction
    logical :: has_null = .false.
    type(html_attribute) :: attributes(most_attributes)
    integer :: attribute_count = 0
    character(len=:), allocatable :: raw_name        ! only this end tag ends the text of a title, script and so on
  end type tokenizer

contains

  subroutine start_tokens(t, state, raw_name)
    type(tokenizer), intent(inout) :: t
    integer, intent(in) :: state
    character(len=*), intent(in) :: raw_name
    t%at = 1
    t%n = 0
    t%state = state
    t%raw_name = raw_name
    t%allows_cdata = .false.
    if (.not. allocated(t%text)) allocate (character(len=4096) :: t%text)
  end subroutine start_tokens

  subroutine next_token(t, page)
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    logical :: is_complete
    do
      t%n = 0
      t%has_null = .false.
      t%attribute_count = 0
      t%tag = 0
      t%first = 1
      call read_text(t, page)
      t%last = t%n
      t%kind = text_token
      if (t%n > 0) return
      t%kind = last_token
      if (t%at > len(page)) return
      t%state = in_data
      call read_markup(t, page, is_complete)
      if (is_complete) return          ! otherwise the page ends within a tag, which is dropped
    end do
  end subroutine next_token

  ! Stops before the markup that ends the text
  subroutine read_text(t, page)
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    if (t%state == in_script) then
      call read_script(t, page)
      return
    end if
    do while (t%at <= len(page))
      call copy_plain(t, page)
      if (t%at > len(page)) exit
      select case (page(t%at:t%at))
      case (achar(0))
        call add_null(t)
      case ('&')
        call add_reference(page, t%at, .false., t%text, t%n)
      case (']')
        if (starts(page, t%at, ']]>')) then
          t%at = t%at + 3
          t%state = in_data
          cycle
        end if
        call take(t, page, 1)
      case ('<')
        if (t%state == in_data) then
          if (starts(page, t%at, '</>')) then
            t%at = t%at + 3
            cycle
          end if
          if (is_markup(page, t%at)) return
        else if (is_raw_end(t, page, t%at)) then
          return
        end if
        call take(t, page, 1)
      end select
    end do
  end subroutine read_text

  ! Everything that means nothing special in the present state
  subroutine copy_plain(t, page)
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    integer :: last
    logical :: has_references, is_cdata, is_plain
    character(len=1) :: c
    has_references = t%state == in_data .or. t%state == in_rcdata
    is_cdata = t%state == in_cdata
    is_plain = t%state == in_plaintext
    last = t%at - 1
    do while (last < len(page))
      c = page(last + 1:last + 1)
      if (c <= '&') then
        if (c == achar(0)) exit
        if (c == '&' .and. has_references) exit
      else if (c == '<') then
        if (.not. is_cdata .and. .not. is_plain) exit
      else if (c == ']') then
        if (is_cdata) exit
      end if
      last = last + 1
    end do
    if (last < t%at) return
    call make_room(t%text, t%n, last - t%at + 1)
    t%text(t%n + 1:t%n + last - t%at + 1) = page(t%at:last)
    t%n = t%n + last - t%at + 1
    t%at = last + 1
  end subroutine copy_plain

  subroutine take(t, page, count)
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    integer, intent(in) :: count
    integer :: last
    last = min(len(page), t%at + count - 1)
    call add_text(t%text, t%n, page(t%at:last))
    t%at = last + 1
  end subroutine take

  subroutine add_null(t)               ! which the tree treats itself in the states data and CDATA
    type(tokenizer), intent(inout) :: t
    t%at = t%at + 1
    if (t%state == in_data .or. t%state == in_cdata) then
      call add_text(t%text, t%n, achar(0))
      t%has_null = .true.
    else
      call add_text(t%text, t%n, unknown_sign)
    end if
  end subroutine add_null

  pure logical function is_raw_end(t, page, at)
    type(tokenizer), intent(in) :: t
    character(len=*), intent(in) :: page
    integer, intent(in) :: at
    is_raw_end = .false.
    if (len(t%raw_name) == 0) return
    is_raw_end = is_tag_of(page, at, '</', t%raw_name)
  end function is_raw_end

  ! level 0: script, 1: behind <!--, 2: behind <!-- and a further <script. The end tag ends a script on the levels 0 and 1
  subroutine read_script(t, page)
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    integer :: level, dashes
    character(len=1) :: c
    level = 0
    dashes = 0
    do while (t%at <= len(page))
      if (level == 0) call copy_plain(t, page)
      if (t%at > len(page)) exit
      c = page(t%at:t%at)
      if (c == '<') then
        dashes = 0
        if (level == 0 .and. starts(page, t%at, '<!--')) then
          call take(t, page, 4)
          level = 1
          dashes = 2
          cycle
        end if
        if (level < 2 .and. is_raw_end(t, page, t%at)) return
        if (level == 1 .and. is_tag_of(page, t%at, '<', 'script')) then
          call take(t, page, 7)
          level = 2
        else if (level == 2 .and. is_tag_of(page, t%at, '</', 'script')) then
          call take(t, page, 8)
          level = 1
        end if
        call take(t, page, 1)
        cycle
      end if
      if (c == achar(0)) then
        call add_null(t)
        dashes = 0
        cycle
      end if
      if (c == '>' .and. dashes >= 2) level = 0
      dashes = merge(dashes + 1, 0, c == '-')
      call take(t, page, 1)
    end do
  end subroutine read_script

  subroutine read_markup(t, page, is_complete)       ! page(t%at:t%at) is <
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    logical, intent(out) :: is_complete
    character(len=1) :: c
    is_complete = .true.
    c = sign_at(page, t%at + 1)
    if (c == '/') then
      if (is_letter(sign_at(page, t%at + 2))) then
        t%at = t%at + 2
        t%kind = end_token
        call read_tag(t, page, is_complete)
      else
        t%at = t%at + 2
        call read_bogus(t, page)
      end if
    else if (c == '?') then
      t%at = t%at + 2
      call read_instruction(t, page, is_complete)
    else if (c == '!') then
      t%at = t%at + 2
      if (starts(page, t%at, '--')) then
        t%at = t%at + 2
        call read_comment(t, page)
      else if (starts(page, t%at, 'doctype')) then
        t%at = t%at + 7
        t%kind = doctype_token
        call read_doctype(page, t%at, t%text, t%n, t%last, t%public, t%system, t%is_quirky)
      else if (t%allows_cdata .and. index(page(t%at:min(len(page), t%at + 6)), '[CDATA[') == 1) then
        t%at = t%at + 7
        t%state = in_cdata
        is_complete = .false.
      else
        call read_bogus(t, page)
      end if
    else
      t%at = t%at + 1
      t%kind = start_token
      call read_tag(t, page, is_complete)
    end if
  end subroutine read_markup

  subroutine read_bogus(t, page)       ! a comment up to the next >
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    integer :: length
    t%kind = comment_token
    length = index(page(t%at:), '>') - 1
    if (length < 0) length = len(page) - t%at + 1
    call add_without_null(t, page(t%at:t%at + length - 1))
    t%last = t%n
    t%at = min(len(page), t%at + length) + 1
  end subroutine read_bogus

  subroutine add_without_null(t, text)
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: text
    integer :: from, null
    from = 1
    do
      null = index(text(from:), achar(0))
      if (null == 0) exit
      call add_text(t%text, t%n, text(from:from + null - 2)//unknown_sign)
      from = from + null
    end do
    call add_text(t%text, t%n, text(from:))
  end subroutine add_without_null

  subroutine read_comment(t, page)
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    integer :: dashes, bang, last, length
    t%kind = comment_token
    if (starts(page, t%at, '>') .or. starts(page, t%at, '->')) then
      t%at = t%at + index(page(t%at:), '>')
      return
    end if
    dashes = index(page(t%at:), '-->')
    if (dashes == 0) dashes = len(page) + 1
    bang = index(page(t%at:min(len(page), t%at + dashes)), '--!>')
    if (bang > 0) then
      length = bang - 1
      last = t%at + bang + 2
    else if (dashes <= len(page)) then
      length = dashes - 1
      last = t%at + dashes + 1
    else
      last = len(page)
      length = last - t%at + 1
      if (index(page(t%at:), '--!') == length - 2 .and. length > 2) then
        length = length - 3
      else if (length > 1 .and. page(max(1, last - 1):last) == '--') then
        length = length - 2
      else if (length > 0 .and. page(last:last) == '-') then
        length = length - 1
      end if
    end if
    call add_without_null(t, page(t%at:t%at + length - 1))
    t%last = t%n
    t%at = last + 1
  end subroutine read_comment

  subroutine read_instruction(t, page, is_complete)  ! such as <?name data>
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    logical, intent(out) :: is_complete
    integer :: first, at, length
    character(len=1) :: c
    is_complete = .true.
    first = t%at
    at = first
    c = sign_at(page, at)
    if (is_letter(c) .or. c == '_') then
      do while (is_letter(c) .or. is_digit(c) .or. c == '-' .or. c == '_')
        at = at + 1
        c = sign_at(page, at)
      end do
    end if
    if (at > len(page)) then
      t%at = at
      is_complete = .false.
      return
    end if
    if (at == first .or. scan(c, blanks//'?>') == 0 .or. starts(page(first:at - 1)//'|', 1, 'xml|') .or. &
        starts(page(first:at - 1)//'|', 1, 'xml-stylesheet|')) then
      t%at = first - 1
      call read_bogus(t, page)
      return
    end if
    t%kind = instruction_token
    call add_text(t%text, t%n, page(first:at - 1))
    t%public = [1, t%n]
    do while (is_blank(sign_at(page, at)))
      at = at + 1
    end do
    t%first = t%n + 1
    length = index(page(at:), '>') - 1
    is_complete = length >= 0
    t%at = len(page) + 1
    if (.not. is_complete) return
    t%at = at + length + 1
    if (length > 0) then
      if (page(at + length - 1:at + length - 1) == '?') length = length - 1
    end if
    call add_without_null(t, page(at:at + length - 1))
    t%last = t%n
  end subroutine read_instruction

  subroutine read_tag(t, page, is_complete)          ! page(t%at:) begins with the name
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    logical, intent(out) :: is_complete
    character(len=1) :: c
    is_complete = .false.
    t%is_closed = .false.
    t%first = 1
    do
      if (t%at > len(page)) return
      c = page(t%at:t%at)
      if (is_blank(c) .or. c == '/' .or. c == '>') exit
      call add_small(t, c)
    end do
    t%last = t%n
    t%tag = find_tag(t%text(1:t%n))
    do
      do while (is_blank(sign_at(page, t%at)))
        t%at = t%at + 1
      end do
      if (t%at > len(page)) return
      c = page(t%at:t%at)
      if (c == '>') exit
      if (c == '/') then
        t%at = t%at + 1
        t%is_closed = sign_at(page, t%at) == '>'
      else
        call read_attribute(t, page)
      end if
    end do
    t%at = t%at + 1
    is_complete = .true.
  end subroutine read_tag

  subroutine add_small(t, c)           ! as a part of a name
    type(tokenizer), intent(inout) :: t
    character(len=1), intent(in) :: c
    t%at = t%at + 1
    if (c == achar(0)) then
      call add_text(t%text, t%n, unknown_sign)
      return
    end if
    if (t%n >= len(t%text)) call make_room(t%text, t%n, 1)
    t%n = t%n + 1
    t%text(t%n:t%n) = lower_letter(c)
  end subroutine add_small

  subroutine read_attribute(t, page)
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    type(html_attribute) :: a
    character(len=1) :: c
    integer :: before
    before = t%n
    a%first = t%n + 1
    do while (t%at <= len(page))
      c = page(t%at:t%at)
      if (is_blank(c) .or. c == '/' .or. c == '>') exit
      if (c == '=' .and. t%n >= a%first) exit
      call add_small(t, c)
    end do
    a%last = t%n
    do while (is_blank(sign_at(page, t%at)))
      t%at = t%at + 1
    end do
    a%from = t%n + 1
    if (sign_at(page, t%at) == '=') then
      t%at = t%at + 1
      call read_value(t, page)
    end if
    a%to = t%n
    if (t%attribute_count == most_attributes .or. has_attribute(t, a)) then
      t%n = before
      return
    end if
    t%attribute_count = t%attribute_count + 1
    t%attributes(t%attribute_count) = a
  end subroutine read_attribute

  pure logical function has_attribute(t, a) result(has)
    type(tokenizer), intent(in) :: t
    type(html_attribute), intent(in) :: a
    integer :: i
    has = .true.
    do i = 1, t%attribute_count
      if (is_same(t%text(t%attributes(i)%first:t%attributes(i)%last), t%text(a%first:a%last))) return
    end do
    has = .false.
  end function has_attribute

  subroutine read_value(t, page)
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    character(len=1) :: c, quote
    integer :: from
    do while (is_blank(sign_at(page, t%at)))
      t%at = t%at + 1
    end do
    quote = sign_at(page, t%at)
    if (quote == '>') return
    if (quote == '"' .or. quote == '''') then
      t%at = t%at + 1
    else
      quote = ' '
    end if
    from = t%at                        ! what is not yet copied
    do while (t%at <= len(page))
      c = page(t%at:t%at)
      if (quote == ' ') then
        if (is_blank(c) .or. c == '>') exit
      else if (c == quote) then
        exit
      end if
      if (c == '&' .or. c == achar(0)) then
        call add_text(t%text, t%n, page(from:t%at - 1))
        if (c == '&') then
          call add_reference(page, t%at, .true., t%text, t%n)
        else
          call add_text(t%text, t%n, unknown_sign)
          t%at = t%at + 1
        end if
        from = t%at
        cycle
      end if
      t%at = t%at + 1
    end do
    call add_text(t%text, t%n, page(from:t%at - 1))
    if (quote /= ' ') t%at = t%at + 1
  end subroutine read_value
end module html_tokens
