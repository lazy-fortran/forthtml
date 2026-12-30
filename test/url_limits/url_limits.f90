! Random addresses: what is read must be ASCII and must be read again as the same: url_limits [NUMBER]
program url_limits
  use html_letters, only: add_text, add_code
  use web_urls
  implicit none
  character(len=*), parameter :: pieces(46) = [character(len=12) :: 'http:', 'https:', 'file:', 'x:', '//', '/', '\', '?', '#', &
    '@', ':', '..', '.', '%2e', '%', '%41', 'C:', 'C|', '[', ']', '::', '1', '0x', '0', '255', '65535', '443', '80', 'a', 'B', &
    'xn--', 'xn--fa-hia', 'xn--a-', '-', '"', '{', 'localhost', '&#', 'ftp:', '%C3%9F', '[::1]', '[1::2.3.4.5]', &
    '%00', 'example.org', '1.2', '..%2E/']
  type(web_url) :: url, base
  character(len=:), allocatable :: address
  character(len=20) :: argument
  logical :: is_right, has_base
  integer :: i, n, count, right
  count = 200000
  call get_command_argument(1, argument)
  if (argument /= '') read (argument, *) count
  call random_init(.true., .true.)
  right = 0
  do i = 1, count
    call make_address(address, n)
    call read_url(address(1:n), base, has_base)
    call make_address(address, n)
    if (choose(2) == 1) then
      call read_url(address(1:n), url, is_right, base)
    else
      call read_url(address(1:n), url, is_right)
    end if
    if (.not. is_right) cycle
    right = right + 1
    call check_url()
  end do
  print '(i0, a, i0, a)', count, ' random addresses, ', right, ' right ones'
  if (right < count/10) error stop 'too few of them are right'

contains

  integer function choose(most)
    integer, intent(in) :: most
    real :: r
    call random_number(r)
    choose = min(most, int(r*most) + 1)
  end function choose

  subroutine make_address(address, n)
    character(len=:), allocatable, intent(inout) :: address
    integer, intent(out) :: n
    integer :: k
    integer, parameter :: ranges(8) = [32, 256, 1536, 2560, 4608, 8192, 44032, 66560]    ! Latin, Arabic, Indian, Korean ...
    n = 0
    if (choose(2) == 1) call add_text(address, n, 'https://')
    do k = 1, choose(10)
      if (choose(4) == 1) then
        call add_code(address, n, ranges(choose(8)) + choose(300))
      else
        call add_text(address, n, trim(pieces(choose(size(pieces)))))
      end if
    end do
  end subroutine make_address

  subroutine check_url()
    type(web_url) :: again
    logical :: is_right
    integer :: i
    do i = 1, url%length
      if (url%text(i:i) > '~' .or. url%text(i:i) < ' ') call fail('has other signs')
    end do
    call read_url(url%text(1:url%length), again, is_right)
    if (.not. is_right) call fail('is not read again')
    if (again%text(1:again%length) /= url%text(1:url%length)) call fail('is read as '//again%text(1:again%length))
    if (any([again%scheme - url%scheme, again%user - url%user, again%password - url%password, again%path - url%path, &
             again%host - url%host, again%query - url%query, again%fragment - url%fragment, again%port - url%port] /= 0)) &
      call fail('has other parts')
  end subroutine check_url

  subroutine fail(reason)
    character(len=*), intent(in) :: reason
    print '(a)', address(1:n), url%text(1:url%length)//' '//reason
    error stop 1
  end subroutine fail
end program url_limits
