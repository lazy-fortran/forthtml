! What the rules for building a tree share: open elements, formatting elements, and the places where nodes go.
! Source: html.spec.whatwg.org/multipage/parsing.html#parse-state and #creating-and-inserting-nodes
module html_building
  use html_letters, only: add_text, is_same, lower
  use html_tag_table
  use html_tokens, only: tokenizer, html_attribute, most_attributes
  use html_trees
  implicit none
  private
  public :: tree_builder, current, adjusted_current, has_mark, is_html, is_scope_end, find_open, set_open, pop, &
            pop_until, pop_to, push, remove_open, insert_element, insert_plain, insert_foreign, insert_text, insert_note, find_place, close_implied, &
            close_p, reconstruct, push_formatting, push_marker, clear_formatting, find_formatting, remove_formatting, &
            new_element, has_template, is_in_template, copy_attributes, same_name, copy_element, is_one_of
  public :: in_scope, in_list_scope, in_button_scope, in_table_scope, most_open, most_formatting, most_templates

  integer, parameter :: in_scope = 1, in_list_scope = 2, in_button_scope = 3, in_table_scope = 4
  integer, parameter :: most_open = 512              ! elements within each other. Deeper ones stand next to each other
  integer, parameter :: most_formatting = 256, most_templates = 512

  integer, parameter, public :: done = 0, again = -1 ! what a rule may give instead of the next rules
  integer, parameter, public :: initial = 1, before_html = 2, before_head = 3, in_head = 4, in_head_noscript = 5, &
    after_head = 6, in_body = 7, in_text = 8, in_table = 9, in_caption = 11, in_column_group = 12, in_table_body = 13, &
    in_row = 14, in_cell = 15, in_template = 16, after_body = 17, in_frameset = 18, after_frameset = 19, &
    after_after_body = 20, after_after_frameset = 21

  type :: tree_builder
    integer :: rules = initial, earlier_rules = initial
    integer :: open(most_open) = 0, depth = 0
    integer :: open_count(0:tag_count) = 0           ! open elements of each tag, in any name space
    integer :: formatting(most_formatting) = 0, formatting_count = 0                       ! 0 is a marker
    integer :: templates(most_templates) = 0, template_count = 0                           ! rules in open templates
    integer :: head = 0, form = 0
    integer :: context = 0                           ! element in whose place a part of a page is read
    logical :: is_frameset_ok = .true.
    logical :: is_fostering = .false.                ! what does not belong in a table goes before it
    logical :: skips_line = .false.                  ! the next end of line does not count
    logical :: has_borrowed_head = .false.           ! the head is open again for one token
    logical :: has_scripts = .false.
  end type tree_builder

contains

  pure integer function current(b)
    type(tree_builder), intent(in) :: b
    current = 1
    if (b%depth > 0) current = b%open(b%depth)
  end function current

  pure integer function adjusted_current(b)
    type(tree_builder), intent(in) :: b
    adjusted_current = current(b)
    if (b%depth == 1 .and. b%context > 0) adjusted_current = b%context
  end function adjusted_current

  pure logical function has_mark(tag, mark)          ! mark: is_special and so on
    integer, intent(in) :: tag, mark
    has_mark = .false.
    if (tag > 0) has_mark = btest(tag_marks(tag), mark)
  end function has_mark

  pure logical function is_html(tree, node, tag)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node, tag
    is_html = tree%nodes(node)%tag == tag .and. tree%nodes(node)%space == html_space
  end function is_html

  pure logical function is_one_of(tree, node, tags)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node, tags(:)
    is_one_of = tree%nodes(node)%space == html_space .and. any(tree%nodes(node)%tag == tags)
  end function is_one_of

  pure logical function is_scope_end(tree, node, scope)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node, scope
    integer :: tag
    tag = tree%nodes(node)%tag
    select case (tree%nodes(node)%space)
    case (html_space)
      if (scope == in_table_scope) then
        is_scope_end = tag == tag_table .or. tag == tag_template .or. tag == tag_html
      else
        is_scope_end = has_mark(tag, is_scope)
        if (scope == in_list_scope) is_scope_end = is_scope_end .or. tag == tag_ol .or. tag == tag_ul
        if (scope == in_button_scope) is_scope_end = is_scope_end .or. tag == tag_button
      end if
    case (math_space)
      is_scope_end = scope /= in_table_scope .and. any(tag == [tag_mi, tag_mo, tag_mn, tag_ms, tag_mtext, tag_annotation_xml])
    case default
      is_scope_end = scope /= in_table_scope .and. any(tag == [tag_foreignobject, tag_desc, tag_title])
    end select
  end function is_scope_end

  ! The place among the open elements of the innermost one with one of the tags, if it is in this scope, otherwise 0
  pure integer function find_open(b, tree, tags, scope) result(at)
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: tags(:), scope
    at = 0
    if (all(b%open_count(tags) == 0)) return
    do at = b%depth, 1, -1
      if (is_one_of(tree, b%open(at), tags)) return
      if (is_scope_end(tree, b%open(at), scope)) exit
    end do
    at = 0
  end function find_open

  pure logical function has_template(b, tree)
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(in) :: tree
    integer :: i
    has_template = .true.
    do i = b%depth, 1, -1
      if (is_html(tree, b%open(i), tag_template)) return
    end do
    has_template = .false.
  end function has_template

  pure logical function is_in_template(b, tree)      ! where the pointer to the form does not count
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(in) :: tree
    is_in_template = has_template(b, tree)
    if (b%context > 0) is_in_template = is_in_template .or. is_html(tree, b%context, tag_template)
  end function is_in_template

  pure logical function same_name(tree, node, t)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(tokenizer), intent(in) :: t
    same_name = tree%nodes(node)%tag == t%tag
    if (same_name .and. t%tag == 0) &
      same_name = is_same(lower(tree%text(tree%nodes(node)%first:tree%nodes(node)%last)), t%text(t%first:t%last))
  end function same_name

  subroutine push(b, tree, node)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: node
    call make_level(b, tree)
    b%depth = b%depth + 1
    b%open(b%depth) = node
    call set_open(b, tree, node, .true.)
  end subroutine push

  subroutine set_open(b, tree, node, is_open)        ! with each change of b%open
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: node
    logical, intent(in) :: is_open
    integer :: tag
    tag = tree%nodes(node)%tag
    tree%nodes(node)%is_open = is_open
    b%open_count(tag) = b%open_count(tag) + merge(1, -1, is_open)
  end subroutine set_open

  subroutine make_level(b, tree)       ! before a node is placed that will be open
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    if (b%depth == most_open) call pop(b, tree)
  end subroutine make_level

  subroutine pop(b, tree)              ! the element html stays
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    if (b%depth < 2) return
    call set_open(b, tree, b%open(b%depth), .false.)
    b%depth = b%depth - 1
  end subroutine pop

  subroutine pop_to(b, tree, depth)    ! which is the number of open elements that stay
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: depth
    do while (b%depth > max(depth, 1))
      call pop(b, tree)
    end do
  end subroutine pop_to

  subroutine pop_until(b, tree, tags)  ! the current element has one of the tags. It stays
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: tags(:)
    do while (b%depth > 1)
      if (is_one_of(tree, current(b), tags)) return
      call pop(b, tree)
    end do
  end subroutine pop_until

  subroutine remove_open(b, tree, node)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: node
    integer :: at
    do at = b%depth, 1, -1
      if (b%open(at) == node) exit
    end do
    if (at < 1) return
    b%open(at:b%depth - 1) = b%open(at + 1:b%depth)
    b%depth = b%depth - 1
    call set_open(b, tree, node, .false.)
  end subroutine remove_open

  subroutine close_implied(b, tree, except, thoroughly)          ! elements whose end tag may be left out
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: except(:)
    logical, intent(in) :: thoroughly
    integer :: tag
    do while (b%depth > 1)
      tag = tree%nodes(current(b))%tag
      if (tree%nodes(current(b))%space /= html_space .or. any(tag == except)) return
      if (.not. has_mark(tag, is_implied) .and. .not. (thoroughly .and. has_mark(tag, is_thorough))) return
      call pop(b, tree)
    end do
  end subroutine close_implied

  subroutine close_p(b, tree)          ! if there is one in button scope
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer :: at
    at = find_open(b, tree, [tag_p], in_button_scope)
    if (at > 0) call pop_to(b, tree, at - 1)
  end subroutine close_p

  ! Where a node goes that belongs into target: as the last child of parent, or before its child after
  pure subroutine find_place(b, tree, target, parent, after)
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: target
    integer, intent(out) :: parent, after
    integer :: at
    parent = target
    after = 0
    if (.not. b%is_fostering) return
    if (.not. is_one_of(tree, target, [tag_table, tag_tbody, tag_tfoot, tag_thead, tag_tr])) return
    parent = b%open(1)
    do at = b%depth, 1, -1
      if (is_html(tree, b%open(at), tag_template)) then
        parent = b%open(at)
        return
      end if
      if (.not. is_html(tree, b%open(at), tag_table)) cycle
      if (tree%nodes(b%open(at))%parent > 0) then
        parent = tree%nodes(b%open(at))%parent
        after = b%open(at)
      else if (at > 1) then
        parent = b%open(at - 1)
      end if
      return
    end do
  end subroutine find_place

  subroutine new_element(tree, tag, name, space, node)
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: tag, space
    character(len=*), intent(in) :: name             ! empty if the tag says it
    integer, intent(out) :: node
    node = new_node(tree, element_node)
    tree%nodes(node)%tag = tag
    tree%nodes(node)%space = space
    if (len(name) == 0) return
    tree%nodes(node)%first = tree%length + 1
    call add_text(tree%text, tree%length, name)
    tree%nodes(node)%last = tree%length
  end subroutine new_element

  subroutine copy_attributes(tree, node, t)          ! those of the token that the element does not have
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: node
    type(tokenizer), intent(in) :: t
    integer :: from, i, k, kept
    logical :: is_new(max(1, t%attribute_count))
    type(html_attribute) :: a
    kept = tree%nodes(node)%to - tree%nodes(node)%from + 1
    if (kept >= most_attributes) return
    do i = 1, t%attribute_count
      is_new(i) = .true.
      if (kept > 0) is_new(i) = has_attribute(tree, node, t%text(t%attributes(i)%first:t%attributes(i)%last)) == 0
    end do
    if (t%attribute_count == 0) return
    if (.not. any(is_new(1:t%attribute_count))) return
    from = tree%attribute_count + 1
    do k = tree%nodes(node)%from, tree%nodes(node)%to
      a = tree%attributes(k)
      call add_attribute(tree, a%space, (tree%text(a%first:a%last)), (tree%text(a%from:a%to)))
    end do
    do i = 1, t%attribute_count
      a = t%attributes(i)
      if (is_new(i)) call add_attribute(tree, a%space, t%text(a%first:a%last), t%text(a%from:a%to))
    end do
    tree%nodes(node)%from = from
    tree%nodes(node)%to = tree%attribute_count
  end subroutine copy_attributes

  subroutine insert_element(b, tree, t)              ! an HTML element for the token
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    call insert_foreign(b, tree, t, '', html_space)
  end subroutine insert_element

  subroutine insert_foreign(b, tree, t, name, space) ! name: if it differs from that of the token
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    character(len=*), intent(in) :: name
    integer, intent(in) :: space
    integer :: node, parent, after
    call make_level(b, tree)
    call find_place(b, tree, current(b), parent, after)
    if (len(name) == 0 .and. t%tag == 0) then
      call new_element(tree, t%tag, t%text(t%first:t%last), space, node)
    else
      call new_element(tree, t%tag, name, space, node)
    end if
    call copy_attributes(tree, node, t)
    call append_node(tree, node, parent, after)
    call push(b, tree, node)
  end subroutine insert_foreign

  subroutine insert_plain(b, tree, tag)              ! an HTML element without attributes
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: tag
    integer :: node, parent, after
    call make_level(b, tree)
    call find_place(b, tree, current(b), parent, after)
    call new_element(tree, tag, '', html_space, node)
    call append_node(tree, node, parent, after)
    call push(b, tree, node)
  end subroutine insert_plain

  subroutine copy_element(tree, node, copy)          ! with the same name and attributes, without a place
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: node
    integer, intent(out) :: copy
    copy = new_node(tree, element_node)
    tree%nodes(copy)%tag = tree%nodes(node)%tag
    tree%nodes(copy)%first = tree%nodes(node)%first
    tree%nodes(copy)%last = tree%nodes(node)%last
    tree%nodes(copy)%from = tree%nodes(node)%from
    tree%nodes(copy)%to = tree%nodes(node)%to
  end subroutine copy_element

  subroutine insert_text(b, tree, text)
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(inout) :: tree
    character(len=*), intent(in) :: text
    integer :: node, parent, after, before
    if (len(text) == 0) return
    call find_place(b, tree, current(b), parent, after)
    if (tree%nodes(parent)%kind == document_node) return
    before = tree%nodes(parent)%last_child
    if (after > 0) before = tree%nodes(after)%before
    if (before > 0) then
      if (tree%nodes(before)%kind == text_node .and. tree%nodes(before)%last == tree%length) then
        call add_text(tree%text, tree%length, text)
        tree%nodes(before)%last = tree%length
        return
      end if
    end if
    node = new_node(tree, text_node)
    tree%nodes(node)%first = tree%length + 1
    call add_text(tree%text, tree%length, text)
    tree%nodes(node)%last = tree%length
    call append_node(tree, node, parent, after)
  end subroutine insert_text

  subroutine insert_note(b, tree, t, kind, target)   ! a comment or an instruction. target 0: into the current element
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    integer, intent(in) :: kind, target
    integer :: node, parent, after
    call find_place(b, tree, current(b), parent, after)
    if (target > 0) then
      parent = target
      after = 0
    end if
    node = new_node(tree, kind)
    if (kind == instruction_node) then
      tree%nodes(node)%from = tree%length + 1
      call add_text(tree%text, tree%length, t%text(t%public(1):t%public(2)))
      tree%nodes(node)%to = tree%length
    end if
    tree%nodes(node)%first = tree%length + 1
    call add_text(tree%text, tree%length, t%text(t%first:t%last))
    tree%nodes(node)%last = tree%length
    call append_node(tree, node, parent, after)
  end subroutine insert_note

  subroutine push_marker(b)
    type(tree_builder), intent(inout) :: b
    call add_formatting(b, 0)
  end subroutine push_marker

  subroutine add_formatting(b, node)   ! the oldest one is dropped if there are too many
    type(tree_builder), intent(inout) :: b
    integer, intent(in) :: node
    if (b%formatting_count == most_formatting) then
      b%formatting(1:most_formatting - 1) = b%formatting(2:most_formatting)
      b%formatting_count = most_formatting - 1
    end if
    b%formatting_count = b%formatting_count + 1
    b%formatting(b%formatting_count) = node
  end subroutine add_formatting

  subroutine push_formatting(b, tree)  ! the current element, of which at most three equal ones stay
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(in) :: tree
    integer :: at, equal, earliest
    equal = 0
    earliest = 0
    do at = b%formatting_count, 1, -1
      if (b%formatting(at) == 0) exit
      if (.not. is_equal(tree, b%formatting(at), current(b))) cycle
      equal = equal + 1
      earliest = b%formatting(at)
    end do
    if (equal >= 3) call remove_formatting(b, earliest)
    call add_formatting(b, current(b))
  end subroutine push_formatting

  pure logical function is_equal(tree, a, b)         ! name and attributes
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: a, b
    integer :: i, k
    is_equal = .false.
    if (tree%nodes(a)%tag /= tree%nodes(b)%tag) return
    if (tree%nodes(a)%to - tree%nodes(a)%from /= tree%nodes(b)%to - tree%nodes(b)%from) return
    do i = tree%nodes(a)%from, tree%nodes(a)%to
      associate (x => tree%attributes(i))
        k = has_attribute(tree, b, tree%text(x%first:x%last))
        if (k == 0) return
        if (.not. is_same(tree%text(x%from:x%to), tree%text(tree%attributes(k)%from:tree%attributes(k)%to))) return
      end associate
    end do
    is_equal = .true.
  end function is_equal

  pure integer function find_formatting(b, tree, tag) result(at) ! behind the last marker, 0 if there is none
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: tag
    do at = b%formatting_count, 1, -1
      if (b%formatting(at) == 0) exit
      if (tree%nodes(b%formatting(at))%tag == tag) return
    end do
    at = 0
  end function find_formatting

  subroutine remove_formatting(b, node)
    type(tree_builder), intent(inout) :: b
    integer, intent(in) :: node
    integer :: at
    at = findloc(b%formatting(1:b%formatting_count), node, dim=1)
    if (at == 0) return
    b%formatting(at:b%formatting_count - 1) = b%formatting(at + 1:b%formatting_count)
    b%formatting_count = b%formatting_count - 1
  end subroutine remove_formatting

  subroutine clear_formatting(b)       ! up to and with the last marker
    type(tree_builder), intent(inout) :: b
    do while (b%formatting_count > 0)
      b%formatting_count = b%formatting_count - 1
      if (b%formatting(b%formatting_count + 1) == 0) return
    end do
  end subroutine clear_formatting

  subroutine reconstruct(b, tree)      ! opens again the formatting elements that were closed by something else
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer :: at, node, parent, after
    do at = b%formatting_count, 1, -1
      if (b%formatting(at) == 0) exit
      if (tree%nodes(b%formatting(at))%is_open) exit
    end do
    do at = at + 1, b%formatting_count
      call make_level(b, tree)
      call find_place(b, tree, current(b), parent, after)
      call copy_element(tree, b%formatting(at), node)
      call append_node(tree, node, parent, after)
      call push(b, tree, node)
      b%formatting(at) = node
    end do
  end subroutine reconstruct
end module html_building
