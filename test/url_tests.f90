! Files with JSON, described in url/README.md of github.com/web-platform-tests/wpt
module url_tests
  use fortstd_json_parse
  use test_files, only: count_test
  use web_urls
  implicit none
  private
  public :: test_urls, test_names

  type :: one_test
    character(len=:), allocatable :: input, base, href, host, port, path, query, fragment, user, password, output
    logical :: has_base = .false., is_wrong = .false.
  end type one_test

contains

  subroutine next_test(p, test, is_there)            ! comments stand between the tests
    type(json_parser_t), intent(inout) :: p
    type(one_test), intent(out) :: test
    logical, intent(out) :: is_there
    type(json_event_t) :: e
    character(len=:), allocatable :: key, value
    is_there = .false.
    do
      call json_parser_next(p, e)
      if (e%event_type == JSON_ERROR) error stop 'wrong JSON in a file of tests'
      if (e%event_type == JSON_OBJECT_START) exit
      if (e%event_type /= JSON_STRING) return
    end do
    is_there = .true.
    do
      call json_parser_next(p, e)
      if (e%event_type /= JSON_KEY) return
      key = e%string_val
      call json_parser_next(p, e)
      value = ''
      if (e%event_type == JSON_STRING .and. allocated(e%string_val)) value = e%string_val
      select case (key)
      case ('input'); test%input = value
      case ('href'); test%href = value
      case ('hostname'); test%host = value
      case ('port'); test%port = value
      case ('pathname'); test%path = value
      case ('search'); test%query = value
      case ('hash'); test%fragment = value
      case ('username'); test%user = value
      case ('password'); test%password = value
      case ('failure'); test%is_wrong = .true.
      case ('base')
        test%base = value
        test%has_base = e%event_type == JSON_STRING
      case ('output')
        test%output = value
        test%is_wrong = e%event_type /= JSON_STRING
      end select
    end do
  end subroutine next_test

  subroutine test_urls(name, text, passed, failed)
    character(len=*), intent(in) :: name, text
    integer, intent(inout) :: passed, failed
    type(json_parser_t) :: p
    type(json_event_t) :: e
    type(one_test) :: test
    type(web_url) :: url, base
    logical :: is_there, is_right
    character(len=:), allocatable :: got
    call json_parser_init_strict(p, text)
    call json_parser_next(p, e)
    do
      call next_test(p, test, is_there)
      if (.not. is_there) exit
      if (test%has_base) then
        call read_url(test%base, base, is_right)
        if (is_right) call read_url(test%input, url, is_right, base)
      else
        call read_url(test%input, url, is_right)
      end if
      got = 'wrong'
      if (is_right) got = url%text(1:url%length)
      if (test%is_wrong) then
        call count_test(.not. is_right, name, test%input, 'wrong', got, passed, failed)
      else
        call count_test(got == test%href, name, test%input//' '//test%base, test%href, got, passed, failed)
        if (is_right) call test_parts(name, test, url, passed, failed)
      end if
    end do
  end subroutine test_urls

  subroutine test_parts(name, test, url, passed, failed)
    character(len=*), intent(in) :: name
    type(one_test), intent(in) :: test
    type(web_url), intent(in) :: url
    integer, intent(inout) :: passed, failed
    character(len=8) :: port
    character(len=:), allocatable :: got, wanted
    port = ''
    if (url%port >= 0) write (port, '(i0)') url%port
    got = '|'//part(url%user, '')//'|'//part(url%password, '')//'|'//part(url%host, '')//'|'//trim(port)//'|'// &
          part(url%path, '')//'|'//part(url%query, '?')//'|'//part(url%fragment, '#')
    wanted = '|'//test%user//'|'//test%password//'|'//test%host//'|'//test%port//'|'//test%path//'|'//test%query// &
             '|'//test%fragment
    call count_test(got == wanted, name, test%input, wanted, got, passed, failed)

  contains

    function part(place, before)
      integer, intent(in) :: place(2)
      character(len=*), intent(in) :: before
      character(len=:), allocatable :: part
      part = ''
      if (place(1) > 0 .and. place(2) >= place(1)) part = before//url%text(place(1):place(2))
    end function part
  end subroutine test_parts

  subroutine test_names(name, text, passed, failed)  ! of hosts
    character(len=*), intent(in) :: name, text
    integer, intent(inout) :: passed, failed
    type(json_parser_t) :: p
    type(json_event_t) :: e
    type(one_test) :: test
    type(web_url) :: url
    logical :: is_there, is_right
    character(len=:), allocatable :: got, whole
    whole = text
    call replace_halves(whole)
    call json_parser_init_strict(p, whole)
    call json_parser_next(p, e)
    do
      call next_test(p, test, is_there)
      if (.not. is_there) exit
      if (len(test%input) == 0) cycle                ! which no URL can contain
      call read_url('https://'//test%input//'/x', url, is_right)
      got = 'wrong'
      if (is_right) got = url%text(url%host(1):url%host(2))
      if (test%is_wrong) then
        call count_test(.not. is_right, name, test%input, 'wrong', got, passed, failed)
      else
        call count_test(got == test%output, name, test%input, test%output, got, passed, failed)
      end if
    end do
  end subroutine test_names

  pure subroutine replace_halves(text) ! of signs in UTF-16 without the other half, as JavaScript does for a URL
    character(len=*), intent(inout) :: text
    integer :: at
    logical :: is_pair
    at = 1
    do while (at + 5 <= len(text))
      if (text(at:at + 2) == '\ud' .and. scan(text(at + 3:at + 3), '89abcdef') == 1) then
        is_pair = .false.
        if (at + 11 <= len(text)) is_pair = scan(text(at + 3:at + 3), '89ab') == 1 .and. text(at + 6:at + 8) == '\ud' &
                                            .and. scan(text(at + 9:at + 9), 'cdef') == 1
        if (.not. is_pair) text(at:at + 5) = '\ufffd'
        at = at + merge(12, 6, is_pair)
      else
        at = at + 1
      end if
    end do
  end subroutine replace_halves
end module url_tests
