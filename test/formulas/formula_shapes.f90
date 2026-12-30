! The tree of a formula in one line: names of elements with their children, and texts as they are
module formula_shapes
  use forthtml, only: element_node, html_tree, next_node, node_name, text_node, find_attribute
  implicit none
  private
  public :: check_marks, shape_of, text_of

contains

  function shape_of(tree, name) result(shape)
    type(html_tree), intent(in) :: tree
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: shape
    integer :: node
    node = first_named(tree, name)
    shape = 'nothing'
    if (node > 0) shape = children(tree, node, repeat(' ', merge(0, 1, name == 'pre')))
  end function shape_of

  recursive function children(tree, node, between) result(shape)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    character(len=*), intent(in) :: between
    character(len=:), allocatable :: shape, one
    integer :: child
    shape = ''
    child = tree%nodes(node)%child
    do while (child > 0)
      one = shape_of_node(tree, child, between)
      if (shape /= '' .and. one /= '') shape = shape//between
      shape = shape//one
      child = tree%nodes(child)%after
    end do
  end function children

  recursive function shape_of_node(tree, node, between) result(shape)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    character(len=*), intent(in) :: between
    character(len=:), allocatable :: shape, inner
    integer :: child, from, to
    shape = ''
    child = tree%nodes(node)%child
    if (tree%nodes(node)%kind == text_node) shape = tree%text(tree%nodes(node)%first:tree%nodes(node)%last)
    if (tree%nodes(node)%kind /= element_node) return
    inner = children(tree, node, between)
    select case (name_of(tree, node))
    case ('annotation', 'mspace')
    case ('semantics', 'mi', 'mn', 'mo', 'mtext', 'mstyle', 'mpadded')
      shape = inner
    case ('mrow')
      shape = inner
      if (child == 0) shape = '{}'
      if (child == 0) return
      if (tree%nodes(child)%after > 0 .and. .not. is_whole(tree, node)) shape = '{'//inner//'}'
    case ('span')
      call find_attribute(tree, node, 'class', from, to)
      shape = tree%text(to:to)//'['//inner//']'
    case default
      shape = name_of(tree, node)//'('//inner//')'
    end select
  end function shape_of_node

  logical function is_whole(tree, node)              ! the row around the formula
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    integer :: above
    above = tree%nodes(node)%parent
    do while (name_of(tree, above) == 'mstyle' .or. (name_of(tree, above) == 'mrow' .and. &
                                                       tree%nodes(tree%nodes(above)%child)%after == 0))
      above = tree%nodes(above)%parent
    end do
    is_whole = name_of(tree, above) == 'semantics'
  end function is_whole

  function name_of(tree, node) result(name)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    character(len=:), allocatable :: name
    call node_name(tree, node, name)
  end function name_of

  integer function first_named(tree, name) result(node)
    type(html_tree), intent(in) :: tree
    character(len=*), intent(in) :: name
    node = 1
    do while (node > 0)
      if (tree%nodes(node)%kind == element_node) then
        if (name_of(tree, node) == name) return
      end if
      node = next_node(tree, node, 1)
    end do
  end function first_named

  subroutine text_of(tree, name, text)
    type(html_tree), intent(in) :: tree
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: text
    integer :: top, node
    text = ''
    top = first_named(tree, name)
    if (top == 0) return
    node = next_node(tree, top, top)
    do while (node > 0)
      if (tree%nodes(node)%kind == text_node) text = text//tree%text(tree%nodes(node)%first:tree%nodes(node)%last)
      node = next_node(tree, node, top)
    end do
  end subroutine text_of

  ! What a strict reader wants: each element ends in its order, and fractions and scripts have as many children as they need
  subroutine check_marks(html, fault)
    character(len=*), intent(in) :: html
    character(len=:), allocatable, intent(out) :: fault
    character(len=12) :: names(0:400)
    integer :: children(0:400), depth, at, behind
    fault = ''
    depth = 0
    children = 0
    at = 1
    do
      behind = index(html(at:), '<')
      if (behind == 0) exit
      at = at + behind
      behind = at + index(html(at:), '>') - 1
      if (html(at:at) == '/') then
        if (names(depth) /= html(at + 1:behind - 1)) fault = 'the end of '//html(at + 1:behind - 1)
        if (needed(names(depth)) > 0 .and. children(depth) /= needed(names(depth))) fault = 'children of '//trim(names(depth))
        depth = depth - 1
      else
        children(depth) = children(depth) + 1
        depth = depth + 1
        names(depth) = html(at:at + scan(html(at:behind), ' >') - 2)
        children(depth) = 0
      end if
      if (depth < 0 .or. depth > 390) fault = 'its depth'
      if (fault /= '') return
      at = behind + 1
    end do
    if (depth > 0) fault = 'an open '//trim(names(depth))
  end subroutine check_marks

  pure integer function needed(name)
    character(len=*), intent(in) :: name
    needed = 0
    if (any(name == [character(len=5) :: 'mfrac', 'mroot', 'msub', 'msup', 'mover'])) needed = 2
    if (name == 'munder') needed = 2
    if (name == 'msubsup' .or. name == 'munderover') needed = 3
  end function needed
end module formula_shapes
