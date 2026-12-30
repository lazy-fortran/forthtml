! html_speed FILE...: megabytes per second for reading pages as trees, and links per second
program html_speed
  use, intrinsic :: iso_fortran_env, only: int64
  use forthtml
  use html_tag_table, only: tag_a
  use web_urls, only: web_url, read_url
  implicit none
  type(html_tree) :: tree
  character(len=1024) :: name
  character(len=:), allocatable :: page, text
  integer :: i, k, n, length, unit, status, nodes
  integer(int64) :: start, finish, rate, bytes, decoding, parsing
  logical :: is_known
  integer(int64) :: linking
  integer :: links
  type(web_url) :: base, url
  links = 0
  linking = 0
  call read_url('https://example.org/doc/page.html', base, is_known)
  bytes = 0
  decoding = 0
  parsing = 0
  nodes = 0
  do i = 1, command_argument_count()
    call get_command_argument(i, name)
    open (newunit=unit, file=trim(name), access='stream', form='unformatted', status='old', action='read', iostat=status)
    if (status /= 0) cycle
    inquire (unit, size=n)
    if (allocated(page)) deallocate (page)
    allocate (character(len=n) :: page)
    if (n > 0) read (unit) page
    close (unit)
    do k = 1, 5
      call system_clock(start, rate)
      call decode_text(page, choose_charset(page, ''), text, length, is_known)
      call system_clock(finish)
      decoding = decoding + finish - start
      if (.not. is_known) cycle
      call system_clock(start)
      call parse_html(text(1:length), tree)
      call system_clock(finish)
      parsing = parsing + finish - start
      bytes = bytes + n
      nodes = nodes + tree%count
      call system_clock(start)
      call read_links()
      call system_clock(finish)
      linking = linking + finish - start
    end do
  end do
  print '(a, i0, a, f0.1, a, f0.1, a)', 'pages ', command_argument_count(), ', decoding ', &
    real(bytes)/1.0e6/(real(decoding)/real(rate)), ' MB/s, tree ', real(bytes)/1.0e6/(real(parsing)/real(rate)), ' MB/s'
  print '(f0.2, a)', real(links)/1.0e6/(real(linking)/real(rate)), ' million links/s'

contains

  subroutine read_links()
    integer :: node, from, to
    logical :: is_right
    do node = 1, tree%count
      if (tree%nodes(node)%tag /= tag_a) cycle
      call find_attribute(tree, node, 'href', from, to)
      if (to < from) cycle
      call read_url(tree%text(from:to), url, is_right, base)
      links = links + 1
    end do
  end subroutine read_links
end program html_speed
