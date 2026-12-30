! Files with JSON, described in tokenizer/README.md of html5lib-tests
module token_tests
  use fortstd_json_parse
  use html_charsets, only: decode_text
  use html_charset_table, only: charset_utf_8
  use html_letters, only: add_text, add_code
  use html_tokens
  use test_files, only: count_test
  implicit none
  private
  public :: test_tokens

  type :: one_test
    character(len=:), allocatable :: input, wanted, last_tag, about
    character(len=40) :: states(8) = ''
    integer :: n = 0, state_count = 0
    logical :: is_escaped = .false., is_possible = .true.
  end type one_test

contains

  subroutine test_tokens(name, text, passed, failed)
    character(len=*), intent(in) :: name, text
    integer, intent(inout) :: passed, failed
    type(json_parser_t) :: p
    type(json_event_t) :: e
    type(one_test) :: test
    integer :: depth, i
    call json_parser_init_strict(p, text)
    call json_parser_next(p, e)
    call json_parser_next(p, e)
    if (e%event_type /= JSON_KEY) return
    if (e%string_val /= 'tests') return              ! the other kind of files is about XML
    call json_parser_next(p, e)
    do
      call json_parser_next(p, e)
      if (e%event_type == JSON_ERROR) error stop 'wrong JSON in a file of tests'
      if (e%event_type /= JSON_OBJECT_START) exit
      test = one_test(input='', wanted='', last_tag='', about='')
      do
        call json_parser_next(p, e)
        if (e%event_type /= JSON_KEY) exit
        call read_member(p, e%string_val, test)
      end do
      if (test%state_count == 0) then
        test%state_count = 1
        test%states(1) = 'Data state'
      end if
      call unescape(test)
      if (.not. test%is_possible) cycle
      do i = 1, test%state_count
        call run_test(name, test, test%states(i), passed, failed)
      end do
    end do
    depth = 0
  end subroutine test_tokens

  subroutine read_member(p, key, test)
    type(json_parser_t), intent(inout) :: p
    character(len=*), intent(in) :: key
    type(one_test), intent(inout) :: test
    type(json_event_t) :: e
    integer :: depth
    call json_parser_next(p, e)
    select case (key)
    case ('input')
      test%input = e%string_val
    case ('description')
      test%about = e%string_val
    case ('lastStartTag')
      test%last_tag = e%string_val
    case ('doubleEscaped')
      test%is_escaped = e%bool_val
    case ('initialStates')
      do
        call json_parser_next(p, e)
        if (e%event_type /= JSON_STRING) exit
        test%state_count = test%state_count + 1
        test%states(test%state_count) = e%string_val
      end do
    case ('output')
      do
        call json_parser_next(p, e)
        if (e%event_type /= JSON_ARRAY_START) exit
        call read_token(p, test)
      end do
    case default
      depth = 0
      do
        if (e%event_type == JSON_ARRAY_START .or. e%event_type == JSON_OBJECT_START) depth = depth + 1
        if (e%event_type == JSON_ARRAY_END .or. e%event_type == JSON_OBJECT_END) depth = depth - 1
        if (depth == 0) exit
        call json_parser_next(p, e)
      end do
    end select
  end subroutine read_member

  ! As lines: kind, name, attributes sorted by name, all between bars
  subroutine read_token(p, test)
    type(json_parser_t), intent(inout) :: p
    type(one_test), intent(inout) :: test
    type(json_event_t) :: e
    character(len=:), allocatable :: line, key
    character(len=2048) :: names(64)
    integer :: count
    count = 0
    call json_parser_next(p, e)
    line = e%string_val
    do
      call json_parser_next(p, e)
      select case (e%event_type)
      case (JSON_ARRAY_END)
        exit
      case (JSON_STRING)
        line = line//'|'//e%string_val
      case (JSON_NULL_VAL)
        line = line//'|null'
      case (JSON_BOOL)
        if (line(1:3) == 'DOC') then
          line = line//merge('|right', '|quirk', e%bool_val)
        else
          key = merge('|/', '| ', e%bool_val)
        end if
      case (JSON_OBJECT_START)
        do
          call json_parser_next(p, e)
          if (e%event_type /= JSON_KEY) exit
          key = e%string_val
          call json_parser_next(p, e)
          count = count + 1
          names(count) = key//'='//e%string_val//'.'
        end do
        key = ''
      end select
    end do
    if (line(1:5) == 'Start') then
      call sort_names(names, count, line)
      line = line//trim(key)
    end if
    if (line(1:3) == 'Cha' .and. test%n > 0) then
      if (index(test%wanted, achar(1), back=.true.) == len(test%wanted) .and. ends_with_text(test%wanted)) then
        test%wanted = test%wanted(1:len(test%wanted) - 1)//line(11:)//achar(1)
        return
      end if
    end if
    test%n = test%n + 1
    test%wanted = test%wanted//line//achar(1)
  end subroutine read_token

  logical function ends_with_text(lines)
    character(len=*), intent(in) :: lines
    integer :: before
    before = index(lines(1:len(lines) - 1), achar(1), back=.true.)
    ends_with_text = index(lines(before + 1:), 'Character') == 1
  end function ends_with_text

  subroutine sort_names(names, count, line)
    character(len=*), intent(inout) :: names(:)
    integer, intent(in) :: count
    character(len=:), allocatable, intent(inout) :: line
    integer :: i, k
    do i = 1, count
      k = minloc(names(1:count), dim=1)
      line = line//'|'//names(k) (1:len_trim(names(k)))
      names(k) = repeat(achar(127), len(names))
    end do
  end subroutine sort_names

  subroutine unescape(test)
    type(one_test), intent(inout) :: test
    if (.not. test%is_escaped) return
    call unescape_text(test%input, test%is_possible)
    if (test%is_possible) call unescape_text(test%wanted, test%is_possible)
  end subroutine unescape

  subroutine unescape_text(text, is_possible)        ! not possible: half a sign of UTF-16, which UTF-8 cannot hold
    character(len=:), allocatable, intent(inout) :: text
    logical, intent(inout) :: is_possible
    character(len=:), allocatable :: new
    integer :: at, n, code
    n = 0
    at = 1
    call add_text(new, n, '')
    do while (at <= len(text))
      if (text(at:min(len(text), at + 1)) == '\u') then
        read (text(at + 2:at + 5), '(z4)') code
        at = at + 6
        if (code >= 55296 .and. code < 57344) then
          is_possible = .false.
          return
        end if
        call add_code(new, n, code)
      else
        call add_text(new, n, text(at:at))
        at = at + 1
      end if
    end do
    text = new(1:n)
  end subroutine unescape_text

  subroutine run_test(name, test, state, passed, failed)
    character(len=*), intent(in) :: name, state
    type(one_test), intent(in) :: test
    integer, intent(inout) :: passed, failed
    type(tokenizer) :: t
    character(len=:), allocatable :: page, got
    integer :: n, number
    logical :: is_known
    number = in_data
    select case (state)
    case ('PLAINTEXT state')
      number = in_plaintext
    case ('RCDATA state')
      number = in_rcdata
    case ('RAWTEXT state')
      number = in_rawtext
    case ('Script data state')
      number = in_script
    case ('CDATA section state')
      number = in_cdata
    end select
    ! decode_text is what turns the ends of lines into one kind. It takes a byte order mark away
    call decode_text(achar(239)//achar(187)//achar(191)//test%input, charset_utf_8, page, n, is_known)
    call start_tokens(t, number, test%last_tag)
    got = ''
    do
      call next_token(t, page(1:n))
      if (t%kind == last_token) exit
      call add_token(t, got)
    end do
    call count_test(got == test%wanted .and. len(got) == len(test%wanted), name//': '//test%about//', '//trim(state), &
                    test%input, test%wanted, got, passed, failed)
  end subroutine run_test

  subroutine add_token(t, lines)
    type(tokenizer), intent(in) :: t
    character(len=:), allocatable, intent(inout) :: lines
    character(len=2048) :: names(64)
    integer :: i
    associate (text => t%text(t%first:t%last))
      select case (t%kind)
      case (text_token)
        if (len(lines) > 0) then
          if (ends_with_text(lines)) then
            lines = lines(1:len(lines) - 1)//text//achar(1)
            return
          end if
        end if
        lines = lines//'Character|'//text
      case (start_token)
        lines = lines//'StartTag|'//text
        do i = 1, t%attribute_count
          associate (a => t%attributes(i))
            names(i) = t%text(a%first:a%last)//'='//t%text(a%from:a%to)//'.'
          end associate
        end do
        call sort_names(names, t%attribute_count, lines)
        if (t%is_closed) lines = lines//'|/'
      case (end_token)
        lines = lines//'EndTag|'//text
      case (comment_token)
        lines = lines//'Comment|'//text
      case (instruction_token)
        lines = lines//'ProcessingInstruction|'//t%text(t%public(1):t%public(2))//'|'//text
      case (doctype_token)
        lines = lines//'DOCTYPE|'
        if (len(text) == 0) lines = lines//'null'
        lines = lines//text//'|'//part(t%public)//'|'//part(t%system)//merge('|quirk', '|right', t%is_quirky)
      end select
    end associate
    lines = lines//achar(1)

  contains

    function part(place)
      integer, intent(in) :: place(2)
      character(len=:), allocatable :: part
      part = 'null'
      if (place(1) > 0) part = t%text(place(1):place(2))
    end function part
  end subroutine add_token
end module token_tests
