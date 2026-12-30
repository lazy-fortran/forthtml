! Files of tests like
!   #data / lines of the page / #errors / ... / #document-fragment / name / #script-on / #document / lines of the tree
module tree_tests
  use forthtml
  use html_letters, only: add_text
  use test_files, only: count_test
  implicit none
  private
  public :: test_trees

  character(len=1), parameter :: line_end = achar(10)

contains

  subroutine test_trees(name, text, passed, failed)
    character(len=*), intent(in) :: name, text
    integer, intent(inout) :: passed, failed
    integer :: from, next, described
    from = index(text, '#data'//line_end)
    do while (from > 0 .and. from < len(text))
      if (index(text(from:), '#description') == 1) from = from + index(text(from:), line_end//'#data'//line_end)
      next = index(text(from:), line_end//line_end//'#data'//line_end)
      described = index(text(from:), line_end//line_end//'#description'//line_end)
      if (next == 0 .or. (described > 0 .and. described < next)) next = described
      if (next == 0) then
        call run_test(name, text(from:), passed, failed)
        exit
      end if
      call run_test(name, text(from:from + next - 1), passed, failed)
      from = from + next + 1
    end do
  end subroutine test_trees

  subroutine run_test(name, test, passed, failed)
    character(len=*), intent(in) :: name, test
    integer, intent(inout) :: passed, failed
    character(len=:), allocatable :: page, wanted, context
    integer :: errors, document, part, last, length
    logical :: is_known
    if (index(test, '<selectedcontent') > 0) return  ! its content is copied by the browser, not by the parser
    errors = index(test, line_end//'#errors'//line_end)
    document = index(test, line_end//'#document'//line_end)
    call decode_text(test(7:errors - 1), find_charset('utf-8'), page, length, is_known)
    page = page(1:length)
    last = len(test)
    do while (test(last:last) == line_end)
      last = last - 1
    end do
    wanted = test(document + 11:last)
    context = ''
    part = index(test(1:document), line_end//'#document-fragment'//line_end)
    if (part > 0) then
      context = test(part + 20:document)
      context = context(1:index(context, line_end) - 1)
    end if
    if (index(test(1:document), line_end//'#script-off') == 0) call try(.true.)
    if (index(test(1:document), line_end//'#script-on') == 0) call try(.false.)

  contains

    subroutine try(has_scripts)
      logical, intent(in) :: has_scripts
      type(html_tree) :: tree
      character(len=:), allocatable :: got
      integer :: top, n
      top = 1
      if (context == '') then
        call parse_html(page, tree, has_scripts=has_scripts)
      else
        if (index(context, 'svg ') == 1) then
          call parse_part(page, context(5:), svg_space, tree, has_scripts=has_scripts)
        else if (index(context, 'math ') == 1) then
          call parse_part(page, context(6:), math_space, tree, has_scripts=has_scripts)
        else
          call parse_part(page, context, html_space, tree, has_scripts=has_scripts)
        end if
        top = tree%nodes(1)%child
      end if
      n = 0
      call write_nodes(tree, top, 0, got, n)
      n = max(n, 1)
      call count_test(got(1:n - 1) == wanted, name, page//' ['//context//']', wanted, got(1:n - 1), passed, failed)
    end subroutine try
  end subroutine run_test

  recursive subroutine write_nodes(tree, top, depth, text, n)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: top, depth
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    character(len=:), allocatable :: name
    integer :: node
    call add_text(text, n, '')
    node = tree%nodes(top)%child
    do while (node > 0)
      associate (x => tree%nodes(node))
        call add_text(text, n, '| '//repeat(' ', 2*depth))
        select case (x%kind)
        case (text_node)
          call add_text(text, n, '"'//tree%text(x%first:x%last))
          do while (tree%nodes(node)%after > 0)
            if (tree%nodes(tree%nodes(node)%after)%kind /= text_node) exit
            node = tree%nodes(node)%after
            call add_text(text, n, tree%text(tree%nodes(node)%first:tree%nodes(node)%last))
          end do
          call add_text(text, n, '"'//line_end)
        case (comment_node)
          call add_text(text, n, '<!-- '//tree%text(x%first:x%last)//' -->'//line_end)
        case (instruction_node)
          call add_text(text, n, '<?'//tree%text(x%from:x%to)//' '//tree%text(x%first:x%last)//'?>'//line_end)
        case (doctype_node)
          call add_text(text, n, '<!DOCTYPE '//tree%text(x%first:x%last))
          if (x%to >= x%from) call add_text(text, n, ' "'//tree%text(x%from:x%from + x%tag - 1)//'" "'// &
                                            tree%text(x%from + x%tag:x%to)//'"')
          call add_text(text, n, '>'//line_end)
        case (element_node)
          call node_name(tree, node, name)
          if (x%space == svg_space) name = 'svg '//name
          if (x%space == math_space) name = 'math '//name
          call add_text(text, n, '<'//name//'>'//line_end)
          call write_attributes(tree, node, depth + 1, text, n)
          if (name == 'template') then
            call add_text(text, n, '| '//repeat(' ', 2*depth + 2)//'content'//line_end)
            call write_nodes(tree, node, depth + 2, text, n)
          else
            call write_nodes(tree, node, depth + 1, text, n)
          end if
        end select
      end associate
      node = tree%nodes(node)%after
    end do
  end subroutine write_nodes

  subroutine write_attributes(tree, node, depth, text, n)        ! sorted by name
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node, depth
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    character(len=6), parameter :: spaces(0:3) = ['      ', 'xlink ', 'xml   ', 'xmlns ']
    character(len=2048), allocatable :: names(:)
    integer, allocatable :: at(:)
    integer :: i, k, count
    count = tree%nodes(node)%to - tree%nodes(node)%from + 1
    allocate (names(count), at(count))
    do i = 1, count
      associate (a => tree%attributes(tree%nodes(node)%from + i - 1))
        names(i) = tree%text(a%first:a%last)
        if (a%space > 0) names(i) = trim(spaces(a%space))//' '//names(i)
        at(i) = tree%nodes(node)%from + i - 1
      end associate
    end do
    do i = 1, count
      k = minloc(names, dim=1)
      associate (a => tree%attributes(at(k)))
        call add_text(text, n, '| '//repeat(' ', 2*depth)//trim(names(k))//'="'//tree%text(a%from:a%to)//'"'//line_end)
      end associate
      names(k) = repeat(achar(127), 2048)
    end do
  end subroutine write_attributes
end module tree_tests
