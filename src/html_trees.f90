! A page as a tree. Nodes are numbers, and all names, values and texts lie in one text, so that a tree is a few arrays.
! Two texts may stand next to each other. They then belong together.
module html_trees
  use html_letters, only: add_text, is_same
  use html_tag_table, only: tag_names
  use html_tokens, only: html_attribute
  implicit none
  private
  public :: html_tree, html_node, clear_tree, new_node, append_node, remove_node, find_attribute, has_attribute, node_name, &
            next_node, node_after, add_attribute
  public :: document_node, element_node, text_node, comment_node, doctype_node, instruction_node
  public :: html_space, svg_space, math_space, xlink_space, xml_space, xmlns_space

  integer, parameter :: document_node = 1, element_node = 2, text_node = 3, comment_node = 4, doctype_node = 5, &
                        instruction_node = 6
  integer, parameter :: html_space = 0, svg_space = 1, math_space = 2                      ! of elements
  integer, parameter :: xlink_space = 1, xml_space = 2, xmlns_space = 3                    ! of attributes, 0 is none

  type :: html_node
    integer :: kind = 0, space = html_space
    integer :: tag = 0                               ! of an element, see html_tag_table. 0: a name that is not there
    integer :: parent = 0, child = 0, last_child = 0, before = 0, after = 0
    integer :: first = 1, last = 0                   ! name of an element or its text, in the text of the tree
    integer :: from = 1, to = 0                      ! its attributes, or the target of an instruction, or the public and the
                                                     ! system name of a doctype. Then tag is the length of the public one
    logical :: is_open = .false.                     ! while the page is read
  end type html_node

  type :: html_tree
    character(len=:), allocatable :: text
    integer :: length = 0
    type(html_node), allocatable :: nodes(:)         ! the first one is the document
    integer :: count = 0
    type(html_attribute), allocatable :: attributes(:)
    integer :: attribute_count = 0
    logical :: is_quirky = .false.
    logical :: is_cut = .false.                      ! the page had more nodes than allowed
  end type html_tree

contains

  subroutine clear_tree(tree)          ! its memory stays for the next page
    type(html_tree), intent(inout) :: tree
    integer :: document
    if (.not. allocated(tree%text)) allocate (character(len=65536) :: tree%text)
    if (.not. allocated(tree%nodes)) allocate (tree%nodes(1024))
    if (.not. allocated(tree%attributes)) allocate (tree%attributes(1024))
    tree%length = 0
    tree%count = 0
    tree%attribute_count = 0
    tree%is_quirky = .false.
    tree%is_cut = .false.
    document = new_node(tree, document_node)
  end subroutine clear_tree

  integer function new_node(tree, kind) result(node)
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: kind
    type(html_node), allocatable :: larger(:)
    if (tree%count == size(tree%nodes)) then
      allocate (larger(2*tree%count))
      larger(1:tree%count) = tree%nodes
      call move_alloc(larger, tree%nodes)
    end if
    node = tree%count + 1
    tree%count = node
    tree%nodes(node) = html_node(kind=kind)
  end function new_node

  subroutine add_attribute(tree, space, name, value)
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: space
    character(len=*), intent(in) :: name, value
    type(html_attribute), allocatable :: larger(:)
    type(html_attribute) :: b
    if (tree%attribute_count == size(tree%attributes)) then
      allocate (larger(2*tree%attribute_count))
      larger(1:tree%attribute_count) = tree%attributes
      call move_alloc(larger, tree%attributes)
    end if
    b%space = space
    b%first = tree%length + 1
    call add_text(tree%text, tree%length, name)
    b%last = tree%length
    b%from = tree%length + 1
    call add_text(tree%text, tree%length, value)
    b%to = tree%length
    tree%attribute_count = tree%attribute_count + 1
    tree%attributes(tree%attribute_count) = b
  end subroutine add_attribute

  subroutine append_node(tree, node, parent, after)  ! as the last child, or before its child after if that is not 0
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: node, parent, after
    integer :: before
    before = tree%nodes(parent)%last_child
    if (after > 0) before = tree%nodes(after)%before
    tree%nodes(node)%parent = parent
    tree%nodes(node)%before = before
    tree%nodes(node)%after = after
    if (before > 0) then
      tree%nodes(before)%after = node
    else
      tree%nodes(parent)%child = node
    end if
    if (after > 0) then
      tree%nodes(after)%before = node
    else
      tree%nodes(parent)%last_child = node
    end if
  end subroutine append_node

  subroutine remove_node(tree, node)
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: node
    integer :: parent, before, after
    parent = tree%nodes(node)%parent
    if (parent == 0) return
    before = tree%nodes(node)%before
    after = tree%nodes(node)%after
    if (before > 0) then
      tree%nodes(before)%after = after
    else
      tree%nodes(parent)%child = after
    end if
    if (after > 0) then
      tree%nodes(after)%before = before
    else
      tree%nodes(parent)%last_child = before
    end if
    tree%nodes(node)%parent = 0
    tree%nodes(node)%before = 0
    tree%nodes(node)%after = 0
  end subroutine remove_node

  pure integer function next_node(tree, node, top) result(next)  ! below top, in the order of the page. 0: none is left
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node, top
    next = tree%nodes(node)%child
    if (next == 0) next = node_after(tree, node, top)
  end function next_node

  pure integer function node_after(tree, node, top) result(next) ! the next one that does not lie in node
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node, top
    integer :: at
    at = node
    next = 0
    do while (at /= top .and. at /= 0)
      next = tree%nodes(at)%after
      if (next > 0) return
      at = tree%nodes(at)%parent
    end do
  end function node_after

  pure integer function has_attribute(tree, node, name) result(number)     ! 0: no
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    character(len=*), intent(in) :: name
    integer :: i
    number = 0
    if (tree%nodes(node)%kind /= element_node) return
    do i = tree%nodes(node)%from, tree%nodes(node)%to
      if (tree%attributes(i)%space /= 0) cycle
      if (is_same(tree%text(tree%attributes(i)%first:tree%attributes(i)%last), name)) then
        number = i
        return
      end if
    end do
  end function has_attribute

  ! The value is tree%text(from:to). It is empty if there is no such attribute
  pure subroutine find_attribute(tree, node, name, from, to)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    character(len=*), intent(in) :: name
    integer, intent(out) :: from, to
    integer :: i
    from = 1
    to = 0
    i = has_attribute(tree, node, name)
    if (i == 0) return
    from = tree%attributes(i)%from
    to = tree%attributes(i)%to
  end subroutine find_attribute

  subroutine node_name(tree, node, name)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    character(len=:), allocatable, intent(out) :: name
    if (tree%nodes(node)%last >= tree%nodes(node)%first) then
      name = tree%text(tree%nodes(node)%first:tree%nodes(node)%last)
    else
      name = trim(tag_names(tree%nodes(node)%tag))
    end if
  end subroutine node_name
end module html_trees
