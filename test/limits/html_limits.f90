! Hostile pages: random and mutated ones, whose trees must hold together, and those that make bad parsers slow or deep.
! html_limits [NUMBER of random pages]
program html_limits
  use, intrinsic :: iso_fortran_env, only: int64
  use forthtml
  use html_letters, only: add_text
  implicit none
  character(len=*), parameter :: pieces(48) = [character(len=32) :: '<p>', '</p>', '<b class=x>', '</b>', '<i>', '</i>', '<a href="?a=1&amp;b=2">', &
    '</a>', '<table>', '</table>', '<tr>', '<td>', '</td>', '<caption>', '<colgroup>', '<col>', '<select>', '<option>', &
    '</select>', '<svg>', '</svg>', '<math>', '<mi>', '<foreignObject>', '<![CDATA[', ']]>', '<template>', '</template>', &
    '<script>', '</script>', '<!--', '-->', '--!>', '<title>', '</title>', '<frameset>', '<body>', '<html lang=de>', '&notin;', &
    '&#x80;', '&am', '<!DOCTYPE html PUBLIC "', '<?x ', '<form>', '</form>', '<li>', '<nobr>', '<button>']
  type(html_tree) :: tree
  integer :: i, count
  character(len=20) :: argument
  count = 20000
  call get_command_argument(1, argument)
  if (argument /= '') read (argument, *) count
  call random_init(.true., .true.)
  do i = 1, count
    call try_random()
  end do
  print '(i0, a)', count, ' random pages'
  call try_slow('deep', '<div>', '', 512)
  call try_slow('deep tables', '<table><td>', '', 512)
  call try_slow('formatting', '<b><i><u><p>', '', 512)
  call try_slow('different formatting', '<font size=', '><p>', 512)
  call try_slow('adoption', '<a><p>', '', 512)
  call try_slow('adoption with end tags', '<b><div>', '</b>', 512)
  call try_slow('foster parents', '<table>x', '', 512)
  call try_slow('open comments', '<!-', '', 4)
  call try_slow('attributes', ' a', '=1', 4, before='<p')
  call try_slow('attributes of the body', '<body a', '=1>', 4)
  call try_slow('references', '&', '&', 4)
  call try_slow('templates', '<template>', '', 512)
  call try_slow('foreign', '<svg><p>', '', 512)
  call try_slow('foreign, deep', '<svg><g>', '</x>', 512)
  call try_slow('forms', '<form><div></form>', '', 1024)   ! the form is closed, but stays around the div
  call try_slow('select', '<select><option><hr>', '', 512)

contains

  integer function choose(most)
    integer, intent(in) :: most
    real :: r
    call random_number(r)
    choose = min(most, int(r*most) + 1)
  end function choose

  subroutine try_random()
    character(len=:), allocatable :: page
    character(len=:), allocatable :: text
    integer :: i, n, length, charset
    logical :: is_known
    n = 0
    call add_text(page, n, '')
    do i = 1, choose(40)
      if (choose(5) == 1) then
        call add_text(page, n, achar(choose(256) - 1))
      else
        call add_text(page, n, trim(pieces(choose(size(pieces)))))
      end if
    end do
    do i = 1, choose(4) - 1
      page(choose(n):choose(n)) = ' '
    end do
    page = page(1:choose(n))
    charset = choose_charset(page, '')
    call decode_text(page, charset, text, length, is_known)
    if (.not. is_known) length = 0
    if (.not. is_utf_8(text(1:length))) error stop 'the text is not UTF-8'
    call parse_html(text(1:length), tree)
    call check_tree()
    call parse_part(text(1:length), trim(merge('td    ', 'select', choose(2) == 1)), html_space, tree)
    call check_tree(may_have_loose=.true.)
  end subroutine try_random

  subroutine check_tree(may_have_loose)
    logical, intent(in), optional :: may_have_loose
    integer :: node, before, steps, child
    steps = 0
    node = 1
    do while (node > 0)
      steps = steps + 1
      if (steps > tree%count) error stop 'the tree has a circle'
      before = 0
      child = tree%nodes(node)%child
      do while (child > 0)
        if (tree%nodes(child)%parent /= node) error stop 'wrong parent'
        if (tree%nodes(child)%before /= before) error stop 'wrong neighbour'
        before = child
        child = tree%nodes(child)%after
      end do
      if (tree%nodes(node)%last_child /= before) error stop 'wrong last child'
      if (tree%nodes(node)%last > tree%length) error stop 'a text outside'
      node = next_node(tree, node, 1)
    end do
    if (present(may_have_loose)) return
    if (tree%nodes(1)%child == 0) error stop 'no html element'
  end subroutine check_tree

  integer function depth_of() result(most)
    integer :: node, depth, k
    most = 0
    do node = tree%count, max(1, tree%count - 2000), -1
      depth = 0
      k = node
      do while (k > 0)
        depth = depth + 1
        k = tree%nodes(k)%parent
      end do
      most = max(most, depth)
    end do
  end function depth_of

  ! A megabyte of the same. first, a number, second, and so on
  subroutine try_slow(name, first, second, deepest, before)
    character(len=*), intent(in) :: name, first, second
    integer, intent(in) :: deepest
    character(len=*), intent(in), optional :: before
    character(len=:), allocatable :: page
    character(len=8) :: number
    integer :: n, i
    integer(int64) :: start, finish, rate
    real :: seconds
    n = 0
    call add_text(page, n, '')
    if (present(before)) call add_text(page, n, before)
    i = 0
    do while (n < 1000000)
      i = i + 1
      write (number, '(i0)') i
      if (second == '') number = ''
      call add_text(page, n, first//trim(number)//second)
    end do
    call system_clock(start, rate)
    call parse_html(page(1:n), tree)
    call system_clock(finish)
    seconds = real(finish - start)/real(rate)
    call check_tree()
    print '(a, f0.2, a, i0, a, i0)', name//': ', seconds, ' s for a megabyte, nodes ', tree%count, ', depth ', depth_of()
    if (depth_of() > deepest + 8) error stop 'too deep'
    if (seconds > 60) error stop 'too slow'
  end subroutine try_slow
end program html_limits
