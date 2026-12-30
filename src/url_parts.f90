! A URL as one text and the places of its parts. Source: url.spec.whatwg.org/#url-representation
module url_parts
  use html_letters, only: add_text, is_letter, is_same
  implicit none
  private
  public :: web_url, is_missing, clear, scheme_is, set_scheme, usual_port, copy_authority, copy_path, shorten, set_no_host
  public :: mark_path, is_slash, has_drive, is_drive

  type :: web_url                      ! each part is given by its first and last place in text
    character(len=:), allocatable :: text
    integer :: length = 0
    integer :: scheme(2) = [1, 0]                    ! without the colon
    integer :: user(2) = [1, 0], password(2) = [1, 0], path(2) = [1, 0]
    integer :: host(2) = [0, -1], query(2) = [0, -1], fragment(2) = [0, -1]    ! first 0: missing, which is not the same as
    integer :: port = -1                                                                                         ! empty
    logical :: is_special = .false.                  ! http, https, ws, wss, ftp and file
    logical :: is_opaque = .false.                   ! such as mailto:a@b
  end type web_url

contains

  pure logical function is_missing(part)
    integer, intent(in) :: part(2)
    is_missing = part(1) == 0
  end function is_missing

  subroutine clear(url)
    type(web_url), intent(inout) :: url
    url%length = 0
    url%scheme = [1, 0]
    url%user = [1, 0]
    url%password = [1, 0]
    url%path = [1, 0]
    url%host = [0, -1]
    url%query = [0, -1]
    url%fragment = [0, -1]
    url%port = -1
    url%is_special = .false.
    url%is_opaque = .false.
  end subroutine clear

  pure logical function scheme_is(url, name)
    type(web_url), intent(in) :: url
    character(len=*), intent(in) :: name
    scheme_is = .false.
    if (url%length > 0) scheme_is = is_same(url%text(url%scheme(1):url%scheme(2)), name)
  end function scheme_is

  subroutine set_scheme(url, name)
    type(web_url), intent(inout) :: url
    character(len=*), intent(in) :: name
    call add_text(url%text, url%length, name)
    url%scheme(2) = url%length
    call add_text(url%text, url%length, ':')
    select case (name)
    case ('http', 'https', 'ws', 'wss', 'ftp', 'file')
      url%is_special = .true.
    end select
  end subroutine set_scheme

  pure integer function usual_port(url) result(port)
    type(web_url), intent(in) :: url
    port = -1
    select case (url%text(url%scheme(1):url%scheme(2)))
    case ('http', 'ws')
      port = 80
    case ('https', 'wss')
      port = 443
    case ('ftp')
      port = 21
    end select
  end function usual_port

  subroutine copy_authority(url, base)               ! base has the same scheme
    type(web_url), intent(inout) :: url
    type(web_url), intent(in) :: base
    if (is_missing(base%host)) return
    call add_text(url%text, url%length, base%text(base%scheme(2) + 2:base%path(1) - 1))
    url%user = base%user
    url%password = base%password
    url%host = base%host
    url%port = base%port
  end subroutine copy_authority

  subroutine copy_path(url, base, with_query)
    type(web_url), intent(inout) :: url
    type(web_url), intent(in) :: base
    logical, intent(in) :: with_query
    url%is_opaque = base%is_opaque
    url%path(1) = url%length + 1
    call add_text(url%text, url%length, base%text(base%path(1):base%path(2)))
    url%path(2) = url%length
    if (.not. with_query .or. is_missing(base%query)) return
    call add_text(url%text, url%length, '?')
    url%query(1) = url%length + 1
    call add_text(url%text, url%length, base%text(base%query(1):base%query(2)))
    url%query(2) = url%length
  end subroutine copy_path

  subroutine shorten(url, is_file)     ! the path by its last part
    type(web_url), intent(inout) :: url
    logical, intent(in) :: is_file
    integer :: slash
    if (url%path(2) < url%path(1)) return
    if (is_file .and. url%path(2) - url%path(1) == 2) then
      if (is_drive(url%text(url%path(1):url%path(2)))) return
    end if
    slash = index(url%text(url%path(1):url%path(2)), '/', back=.true.)
    url%path(2) = url%path(1) + slash - 2
    url%length = url%path(2)
  end subroutine shorten

  subroutine set_no_host(url)
    type(web_url), intent(inout) :: url
    call add_text(url%text, url%length, '//')
    url%host = [url%length + 1, url%length]
  end subroutine set_no_host

  pure logical function is_slash(c, is_special)
    character(len=1), intent(in) :: c
    logical, intent(in) :: is_special
    is_slash = c == '/' .or. (is_special .and. c == '\')
  end function is_slash

  pure logical function has_drive(text)              ! begins with C: or C|, and nothing else in the same part of a path
    character(len=*), intent(in) :: text
    has_drive = .false.
    if (len(text) < 2) return
    if (.not. is_letter(text(1:1)) .or. scan(text(2:2), ':|') == 0) return
    has_drive = len(text) == 2
    if (len(text) > 2) has_drive = scan(text(3:3), '/\?#') > 0
  end function has_drive

  pure logical function is_drive(path)               ! begins with /C:
    character(len=*), intent(in) :: path
    is_drive = .false.
    if (len(path) >= 3) is_drive = path(1:1) == '/' .and. path(3:3) == ':' .and. has_drive(path(2:))
  end function is_drive

  ! Without a host //a would be read as one. The signs /. in front do not belong to the path
  subroutine mark_path(url)
    type(web_url), intent(inout) :: url
    character(len=:), allocatable :: rest
    if (.not. is_missing(url%host) .or. url%path(2) <= url%path(1)) return
    if (url%text(url%path(1):url%path(1) + 1) /= '//') return
    rest = url%text(url%path(1):url%length)
    url%length = url%path(1) - 1
    call add_text(url%text, url%length, '/.')
    call add_text(url%text, url%length, rest)
    url%path = url%path + 2
    if (.not. is_missing(url%query)) url%query = url%query + 2
    if (.not. is_missing(url%fragment)) url%fragment = url%fragment + 2
  end subroutine mark_path
end module url_parts
