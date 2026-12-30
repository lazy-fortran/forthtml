! End tags of formatting elements in a wrong order, as in <b><i></b></i> or <b><p></b></p>.
! Source: html.spec.whatwg.org/multipage/parsing.html#adoption-agency-algorithm
module html_adoption
  use html_building
  use html_tag_table
  use html_trees
  implicit none
  private
  public :: adoption_agency

contains

  subroutine adoption_agency(b, tree, tag, is_ordinary)          ! is_ordinary: to be treated as any other end tag
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: tag
    logical, intent(out) :: is_ordinary
    integer :: round, at, node, block_at
    is_ordinary = .false.
    if (is_html(tree, current(b), tag)) then
      if (all(b%formatting(1:b%formatting_count) /= current(b))) then
        call pop(b, tree)
        return
      end if
    end if
    do round = 1, 8
      at = find_formatting(b, tree, tag)
      is_ordinary = at == 0
      if (is_ordinary) return
      node = b%formatting(at)
      if (.not. tree%nodes(node)%is_open) then
        call remove_formatting(b, node)
        return
      end if
      call find_block(b, tree, node, at, block_at)
      if (at == 0) return
      if (block_at == 0) then
        call pop_to(b, tree, at - 1)
        call remove_formatting(b, node)
        return
      end if
      call move_block(b, tree, node, at, block_at)
    end do
  end subroutine adoption_agency

  ! at: place of the formatting element node among the open ones, 0 if it is not in scope. block_at: of the outermost special
  ! element in it, 0 if there is none
  pure subroutine find_block(b, tree, node, at, block_at)
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    integer, intent(out) :: at, block_at
    logical :: is_in_scope, is_block
    is_in_scope = .true.
    block_at = 0
    do at = b%depth, 1, -1
      if (b%open(at) == node) exit
      if (tree%nodes(b%open(at))%space == html_space) then
        is_block = has_mark(tree%nodes(b%open(at))%tag, is_special)
      else
        is_block = is_scope_end(tree, b%open(at), in_scope)
      end if
      if (is_block) block_at = at
      if (is_scope_end(tree, b%open(at), in_scope)) is_in_scope = .false.
    end do
    if (.not. is_in_scope) at = 0
  end subroutine find_block

  subroutine move_block(b, tree, formatting, at, block_at)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: formatting, at, block_at
    integer :: ancestor, block, last, mark, parent, after, copy, child
    ancestor = b%open(at - 1)
    block = b%open(block_at)
    mark = findloc(b%formatting(1:b%formatting_count), formatting, dim=1)
    call move_between(b, tree, at, block_at, block, last, mark)
    call remove_node(tree, last)
    call find_place(b, tree, ancestor, parent, after)
    call append_node(tree, last, parent, after)
    call copy_element(tree, formatting, copy)
    do
      child = tree%nodes(block)%child
      if (child == 0) exit
      call remove_node(tree, child)
      call append_node(tree, child, copy, 0)
    end do
    call append_node(tree, copy, block, 0)
    call replace_formatting(b, formatting, copy, mark)
    call remove_open(b, tree, formatting)
    call open_behind(b, tree, copy, block)
  end subroutine move_block

  ! The elements between the formatting element and the block become copies around the block. mark is the place in the list of
  ! formatting elements before which the copy of the formatting element will go
  subroutine move_between(b, tree, at, block_at, block, last, mark)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: at, block_at, block
    integer, intent(out) :: last
    integer, intent(inout) :: mark
    integer :: i, k, node, copy, place
    last = block
    i = 0
    do k = block_at - 1, at + 1, -1
      i = i + 1
      node = b%open(k)
      place = findloc(b%formatting(1:b%formatting_count), node, dim=1)
      if (i > 3 .and. place > 0) then
        call remove_formatting(b, node)
        if (place < mark) mark = mark - 1
        place = 0
      end if
      if (place == 0) then
        call remove_open(b, tree, node)
        cycle
      end if
      call copy_element(tree, node, copy)
      b%formatting(place) = copy
      call set_open(b, tree, node, .false.)
      b%open(k) = copy
      call set_open(b, tree, copy, .true.)
      if (last == block) mark = place + 1
      call remove_node(tree, last)
      call append_node(tree, last, copy, 0)
      last = copy
    end do
  end subroutine move_between

  subroutine replace_formatting(b, old, new, mark)   ! old leaves the list, and new goes before what stands at mark
    type(tree_builder), intent(inout) :: b
    integer, intent(in) :: old, new, mark
    integer :: from, to
    from = findloc(b%formatting(1:b%formatting_count), old, dim=1)
    to = mark
    if (from < mark) to = mark - 1
    call remove_formatting(b, old)
    b%formatting(to + 1:b%formatting_count + 1) = b%formatting(to:b%formatting_count)
    b%formatting(to) = new
    b%formatting_count = b%formatting_count + 1
  end subroutine replace_formatting

  subroutine open_behind(b, tree, node, other)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: node, other
    integer :: at
    at = findloc(b%open(1:b%depth), other, dim=1)
    b%open(at + 2:b%depth + 1) = b%open(at + 1:b%depth)
    b%open(at + 1) = node
    b%depth = b%depth + 1
    call set_open(b, tree, node, .true.)
  end subroutine open_behind
end module html_adoption
