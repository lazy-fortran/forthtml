! html_speed FILE...: megabytes per second for reading pages as trees
program html_speed
  use, intrinsic :: iso_fortran_env, only: int64
  use forthtml
  implicit none
  type(html_tree) :: tree
  character(len=1024) :: name
  character(len=:), allocatable :: page, text
  integer :: i, k, n, length, unit, status, nodes
  integer(int64) :: start, finish, rate, bytes, decoding, parsing
  logical :: is_known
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
    end do
  end do
  print '(a, i0, a, f0.1, a, f0.1, a)', 'pages ', command_argument_count(), ', decoding ', &
    real(bytes)/1.0e6/(real(decoding)/real(rate)), ' MB/s, tree ', real(bytes)/1.0e6/(real(parsing)/real(rate)), ' MB/s'
end program html_speed
