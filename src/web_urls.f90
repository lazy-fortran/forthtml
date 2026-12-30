! URLs as browsers read them. Source: url.spec.whatwg.org/#url-parsing
!   call read_url('../a?b', url, is_right, base)     url%text(1:url%length) is the whole address in its normal form
module web_urls
  use html_letters, only: add_text, is_digit, is_letter, is_same, lower_letter, make_room
  use url_hosts, only: add_host
  use url_parts
  use url_signs, only: add_encoded, control_set, fragment_set, query_set, special_query_set, path_set, user_set
  implicit none
  private
  public :: web_url, read_url, is_missing

  type :: reader                       ! an address without the signs that do not count
    character(len=:), allocatable :: text
    integer :: at = 1, last = 0
  end type reader

contains

  subroutine read_url(address, url, is_right, base)  ! address is UTF-8. Its memory in url is used again
    character(len=*), intent(in) :: address
    type(web_url), intent(inout) :: url
    logical, intent(out) :: is_right
    type(web_url), intent(in), optional :: base
    type(reader) :: r
    call take_signs(address, r)
    call clear(url)
    call make_room(url%text, 0, r%last + 16)
    call read_scheme(r, url)
    if (url%length == 0) then
      is_right = present(base)
      if (is_right) call read_without_scheme(r, url, is_right, base)
    else if (scheme_is(url, 'file')) then
      call read_file(r, url, is_right, base)
    else if (url%is_special) then
      call read_special(r, url, is_right, base)
    else
      call read_other(r, url, is_right)
    end if
    if (is_right) then
      call mark_path(url)
    else
      call clear(url)
    end if
  end subroutine read_url

  subroutine read_without_scheme(r, url, is_right, base)
    type(reader), intent(inout) :: r
    type(web_url), intent(inout) :: url
    logical, intent(out) :: is_right
    type(web_url), intent(in) :: base
    is_right = base%length > 0 .and. (.not. base%is_opaque .or. sign_of(r) == '#')
    if (.not. is_right) return
    call set_scheme(url, base%text(base%scheme(1):base%scheme(2)))
    if (base%is_opaque) then
      call copy_path(url, base, .true.)
      call read_fragment(r, url)
    else if (scheme_is(url, 'file')) then
      call read_file(r, url, is_right, base)
    else
      call read_relative(r, url, is_right, base)
    end if
  end subroutine read_without_scheme

  subroutine take_signs(address, r)
    character(len=*), intent(in) :: address
    type(reader), intent(out) :: r
    integer :: first, last, i
    first = 1
    last = len(address)
    do while (first <= last)
      if (address(first:first) > ' ') exit
      first = first + 1
    end do
    do while (last >= first)
      if (address(last:last) > ' ') exit
      last = last - 1
    end do
    r%text = address(first:last)
    r%last = len(r%text)
    if (scan(r%text, achar(9)//achar(10)//achar(13)) == 0) return
    r%last = 0
    do i = 1, len(r%text)
      if (r%text(i:i) == achar(9) .or. r%text(i:i) == achar(10) .or. r%text(i:i) == achar(13)) cycle
      r%last = r%last + 1
      r%text(r%last:r%last) = r%text(i:i)
    end do
  end subroutine take_signs

  pure character(len=1) function sign_of(r, more)    ! the next one, or achar(0) at the end
    type(reader), intent(in) :: r
    integer, intent(in), optional :: more
    integer :: at
    at = r%at
    if (present(more)) at = at + more
    sign_of = achar(0)
    if (at <= r%last) sign_of = r%text(at:at)
  end function sign_of

  subroutine read_scheme(r, url)
    type(reader), intent(inout) :: r
    type(web_url), intent(inout) :: url
    character(len=:), allocatable :: name
    integer :: i
    character(len=1) :: c
    if (.not. is_letter(sign_of(r))) return
    do i = 1, r%last
      c = r%text(i:i)
      if (.not. (is_letter(c) .or. is_digit(c) .or. c == '+' .or. c == '-' .or. c == '.')) exit
    end do
    if (i > r%last .or. c /= ':') return
    allocate (character(len=i - 1) :: name)
    name = r%text(1:i - 1)
    do i = 1, len(name)
      name(i:i) = lower_letter(name(i:i))
    end do
    call set_scheme(url, name)
    r%at = len(name) + 2
  end subroutine read_scheme

  subroutine read_special(r, url, is_right, base)    ! behind the scheme
    type(reader), intent(inout) :: r
    type(web_url), intent(inout) :: url
    logical, intent(out) :: is_right
    type(web_url), intent(in), optional :: base
    if (present(base)) then
      if (scheme_is(base, url%text(1:url%scheme(2))) .and. .not. (sign_of(r) == '/' .and. sign_of(r, 1) == '/')) then
        call read_relative(r, url, is_right, base)
        return
      end if
    end if
    do while (is_slash(sign_of(r), .true.))
      r%at = r%at + 1
    end do
    call read_authority(r, url, is_right)
  end subroutine read_special

  subroutine read_other(r, url, is_right)            ! a scheme that the standard does not know
    type(reader), intent(inout) :: r
    type(web_url), intent(inout) :: url
    logical, intent(out) :: is_right
    integer :: first
    is_right = .true.
    if (sign_of(r) /= '/') then
      url%is_opaque = .true.
      first = r%at
      do while (r%at <= r%last)
        if (sign_of(r) == '?' .or. sign_of(r) == '#') exit
        r%at = r%at + 1
      end do
      url%path(1) = url%length + 1
      call add_encoded(url%text, url%length, r%text(first:r%at - 1), control_set)
      if (r%at <= r%last .and. r%at > first) then
        if (r%text(r%at - 1:r%at - 1) == ' ') then
          url%length = url%length - 1
          call add_text(url%text, url%length, '%20')
        end if
      end if
      url%path(2) = url%length
      call read_query(r, url)
    else if (sign_of(r, 1) == '/') then
      r%at = r%at + 2
      call read_authority(r, url, is_right)
    else
      call read_path(r, url)
    end if
  end subroutine read_other

  subroutine read_relative(r, url, is_right, base)
    type(reader), intent(inout) :: r
    type(web_url), intent(inout) :: url
    logical, intent(out) :: is_right
    type(web_url), intent(in) :: base
    is_right = .true.
    if (is_slash(sign_of(r), url%is_special) .and. is_slash(sign_of(r, 1), url%is_special)) then
      r%at = r%at + 2
      do while (url%is_special .and. is_slash(sign_of(r), .true.))
        r%at = r%at + 1
      end do
      call read_authority(r, url, is_right)
      return
    end if
    call copy_authority(url, base)
    if (is_slash(sign_of(r), url%is_special)) then
      call read_path(r, url)
    else
      call read_behind(r, url, base)
    end if
  end subroutine read_relative

  subroutine read_behind(r, url, base)               ! what is relative to the path of the base
    type(reader), intent(inout) :: r
    type(web_url), intent(inout) :: url
    type(web_url), intent(in) :: base
    if (r%at > r%last .or. sign_of(r) == '#') then
      call copy_path(url, base, .true.)
      call read_fragment(r, url)
    else if (sign_of(r) == '?') then
      call copy_path(url, base, .false.)
      call read_query(r, url)
    else
      call copy_path(url, base, .false.)
      call shorten(url, scheme_is(url, 'file'))
      call read_path(r, url)
    end if
  end subroutine read_behind

  subroutine read_authority(r, url, is_right)        ! user:password@host:port and the rest
    type(reader), intent(inout) :: r
    type(web_url), intent(inout) :: url
    logical, intent(out) :: is_right
    integer :: last, at, i
    is_right = .false.
    last = r%at
    at = 0
    do while (last <= r%last)
      if (is_slash(r%text(last:last), url%is_special) .or. scan(r%text(last:last), '?#') > 0) exit
      if (r%text(last:last) == '@') at = last
      last = last + 1
    end do
    last = last - 1
    call add_text(url%text, url%length, '//')
    if (at > 0) then
      if (at == last) return           ! nothing behind the @
      call add_user(r%text(r%at:at - 1), url)
      r%at = at + 1
    end if
    at = 0
    do i = r%at, last                  ! the first colon outside of brackets
      if (r%text(i:i) == '[') at = -1
      if (r%text(i:i) == ']') at = 0
      if (r%text(i:i) == ':' .and. at == 0) exit
    end do
    if (i == r%at .and. (i <= last .or. url%is_special)) return            ! no host
    url%host(1) = url%length + 1
    is_right = .true.
    if (i > r%at) call add_host(r%text(r%at:i - 1), url%is_special, url%text, url%length, is_right)
    if (.not. is_right) return
    url%host(2) = url%length
    if (i <= last) call read_port(r%text(i + 1:last), url, is_right)
    if (.not. is_right) return
    r%at = last + 1
    call read_path(r, url)
  end subroutine read_authority

  subroutine add_user(text, url)
    character(len=*), intent(in) :: text
    type(web_url), intent(inout) :: url
    integer :: colon
    if (len(text) == 0 .or. text == ':') return
    colon = index(text, ':')
    if (colon == 0) colon = len(text) + 1
    url%user(1) = url%length + 1
    call add_encoded(url%text, url%length, text(1:colon - 1), user_set)
    url%user(2) = url%length
    if (colon < len(text)) then
      call add_text(url%text, url%length, ':')
      url%password(1) = url%length + 1
      call add_encoded(url%text, url%length, text(colon + 1:), user_set)
      url%password(2) = url%length
    end if
    call add_text(url%text, url%length, '@')
  end subroutine add_user

  subroutine read_port(text, url, is_right)
    character(len=*), intent(in) :: text
    type(web_url), intent(inout) :: url
    logical, intent(out) :: is_right
    character(len=6) :: number
    integer :: i, port
    is_right = verify(text, '0123456789') == 0
    if (.not. is_right .or. len(text) == 0) return
    port = 0
    do i = 1, len(text)
      port = 10*port + iachar(text(i:i)) - 48
      is_right = port < 65536
      if (.not. is_right) return
    end do
    if (port == usual_port(url)) return
    url%port = port
    write (number, '(a, i0)') ':', port
    call add_text(url%text, url%length, trim(number))
  end subroutine read_port

  subroutine read_file(r, url, is_right, base)
    type(reader), intent(inout) :: r
    type(web_url), intent(inout) :: url
    logical, intent(out) :: is_right
    type(web_url), intent(in), optional :: base
    logical :: has_base
    is_right = .true.
    has_base = present(base)
    if (has_base) has_base = scheme_is(base, 'file')
    if (is_slash(sign_of(r), .true.) .and. is_slash(sign_of(r, 1), .true.)) then
      r%at = r%at + 2
      call read_file_host(r, url, is_right)
      return
    end if
    if (has_base) then
      call copy_authority(url, base)
    else
      call set_no_host(url)
    end if
    if (is_slash(sign_of(r), .true.)) then
      if (has_base .and. .not. has_drive(r%text(r%at + 1:r%last))) then
        if (is_drive(base%text(base%path(1):base%path(2)))) then
          url%path(1) = url%length + 1
          call add_text(url%text, url%length, base%text(base%path(1):base%path(1) + 2))
          url%path(2) = url%length
        end if
      end if
      call read_path(r, url)
    else if (has_base .and. .not. has_drive(r%text(r%at:r%last))) then
      call read_behind(r, url, base)
    else
      call read_path(r, url)
    end if
  end subroutine read_file

  subroutine read_file_host(r, url, is_right)
    type(reader), intent(inout) :: r
    type(web_url), intent(inout) :: url
    logical, intent(out) :: is_right
    integer :: last
    is_right = .true.
    call set_no_host(url)
    last = r%at
    do while (last <= r%last)
      if (scan(r%text(last:last), '/\?#') > 0) exit
      last = last + 1
    end do
    last = last - 1
    if (last >= r%at .and. .not. (last - r%at == 1 .and. has_drive(r%text(r%at:last)))) then
      call add_host(r%text(r%at:last), .true., url%text, url%length, is_right)
      if (.not. is_right) return
      if (is_same(url%text(url%host(1):url%length), 'localhost')) url%length = url%host(1) - 1
      url%host(2) = url%length
      r%at = last + 1
    end if
    call read_path(r, url)
  end subroutine read_file_host

  subroutine read_path(r, url)         ! and all behind it. It adds to the path that is already there
    type(reader), intent(inout) :: r
    type(web_url), intent(inout) :: url
    integer :: first
    logical :: is_last, is_file
    is_file = scheme_is(url, 'file')
    if (url%path(2) < url%path(1)) url%path = [url%length + 1, url%length]
    if (url%is_special .or. (r%at <= r%last .and. scan(sign_of(r), '?#') == 0)) then
      if (is_slash(sign_of(r), url%is_special)) r%at = r%at + 1
      is_last = .false.
      do while (.not. is_last)
        first = r%at
        do while (r%at <= r%last)
          if (is_slash(r%text(r%at:r%at), url%is_special) .or. scan(r%text(r%at:r%at), '?#') > 0) exit
          r%at = r%at + 1
        end do
        is_last = .not. is_slash(sign_of(r), url%is_special)
        call add_part(url, r%text(first:r%at - 1), is_last, is_file)
        if (.not. is_last) r%at = r%at + 1
      end do
    end if
    call read_query(r, url)
  end subroutine read_path

  subroutine add_part(url, part, is_last, is_file)
    type(web_url), intent(inout) :: url
    character(len=*), intent(in) :: part
    logical, intent(in) :: is_last, is_file
    integer :: first
    select case (dots(part))
    case (2)
      call shorten(url, is_file)
      if (is_last) call add_text(url%text, url%length, '/')
    case (1)
      if (is_last) call add_text(url%text, url%length, '/')
    case default
      first = url%length + 1
      call add_text(url%text, url%length, '/')
      call add_encoded(url%text, url%length, part, path_set)
      if (is_file .and. first == url%path(1) .and. len(part) == 2) then
        if (has_drive(part)) url%text(url%length:url%length) = ':'
      end if
    end select
    url%path(2) = url%length
  end subroutine add_part

  pure integer function dots(part)     ! 1 for a dot, 2 for two, 0 for anything else. They may be written as %2e
    character(len=*), intent(in) :: part
    integer :: at
    dots = 0
    at = 1
    do while (at <= len(part))
      if (part(at:at) == '.') then
        at = at + 1
      else if (at + 2 <= len(part) .and. part(at:at) == '%') then
        if (part(at + 1:at + 1) /= '2' .or. lower_letter(part(at + 2:at + 2)) /= 'e') exit
        at = at + 3
      else
        exit
      end if
      dots = dots + 1
    end do
    if (at <= len(part) .or. dots > 2) dots = 0
  end function dots

  subroutine read_query(r, url)        ! and the fragment
    type(reader), intent(inout) :: r
    type(web_url), intent(inout) :: url
    integer :: last
    if (sign_of(r) == '?') then
      last = index(r%text(r%at:r%last), '#')
      last = merge(r%last, r%at + last - 2, last == 0)
      call add_text(url%text, url%length, '?')
      url%query(1) = url%length + 1
      call add_encoded(url%text, url%length, r%text(r%at + 1:last), merge(special_query_set, query_set, url%is_special))
      url%query(2) = url%length
      r%at = last + 1
    end if
    call read_fragment(r, url)
  end subroutine read_query

  subroutine read_fragment(r, url)
    type(reader), intent(inout) :: r
    type(web_url), intent(inout) :: url
    if (sign_of(r) /= '#') return
    call add_text(url%text, url%length, '#')
    url%fragment(1) = url%length + 1
    call add_encoded(url%text, url%length, r%text(r%at + 1:r%last), fragment_set)
    url%fragment(2) = url%length
  end subroutine read_fragment
end module web_urls
