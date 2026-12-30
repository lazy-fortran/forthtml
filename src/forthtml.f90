! HTML as browsers read it. Source: html.spec.whatwg.org/multipage/parsing.html
!   call parse_html(page, tree)                      page in UTF-8, see decode_text
module forthtml
  use html_body_rules, only: rules_in_body
  use html_building
  use html_charsets, only: choose_charset, decode_text, charset_name, find_charset, is_utf_8
  use html_foreign, only: adjust_attributes, svg_name
  use html_letters, only: is_same, lower, blanks
  use html_page_rules, only: rules_outside, reset_rules
  use html_references, only: decode_references
  use html_table_rules, only: rules_of_tables
  use html_tag_table
  use html_tokens
  use html_trees
  implicit none
  private
  public :: parse_html, parse_part, usual_most_nodes
  public :: html_tree, html_node, find_attribute, has_attribute, node_name, next_node, node_after, find_tag
  public :: document_node, element_node, text_node, comment_node, doctype_node, instruction_node
  public :: html_space, svg_space, math_space
  public :: choose_charset, decode_text, charset_name, find_charset, is_utf_8, decode_references

  integer, parameter :: usual_most_nodes = 1000000

contains

  ! tree%is_cut: the page had more nodes, and its end is missing in the tree. has_scripts: noscript elements hold only text
  subroutine parse_html(page, tree, most_nodes, has_scripts)
    character(len=*), intent(in) :: page
    type(html_tree), intent(inout) :: tree
    integer, intent(in), optional :: most_nodes
    logical, intent(in), optional :: has_scripts
    type(tree_builder) :: b
    type(tokenizer) :: t
    if (present(has_scripts)) b%has_scripts = has_scripts
    call clear_tree(tree)
    call start_tokens(t, in_data, '')
    call build(b, tree, t, page, most_nodes)
  end subroutine parse_html

  ! What would stand in the element tag, for example in a div. The nodes are the children of the only child of the document
  subroutine parse_part(page, name, space, tree, most_nodes, has_scripts)
    character(len=*), intent(in) :: page, name
    integer, intent(in) :: space
    type(html_tree), intent(inout) :: tree
    integer, intent(in), optional :: most_nodes
    logical, intent(in), optional :: has_scripts
    type(tree_builder) :: b
    type(tokenizer) :: t
    integer :: state, tag, root
    if (present(has_scripts)) b%has_scripts = has_scripts
    call clear_tree(tree)
    tag = find_tag(lower(name))
    call new_element(tree, tag, name, space, b%context)
    state = in_data
    if (space == html_space) then
      select case (tag)
      case (tag_title, tag_textarea)
        state = in_rcdata
      case (tag_style, tag_xmp, tag_iframe, tag_noembed, tag_noframes)
        state = in_rawtext
      case (tag_script)
        state = in_script
      case (tag_noscript)
        if (b%has_scripts) state = in_rawtext
      case (tag_plaintext)
        state = in_plaintext
      case (tag_template)
        b%template_count = 1
        b%templates(1) = in_template
      case (tag_form)
        b%form = b%context
      end select
    end if
    call start_tokens(t, state, '')    ! no end tag ends a text whose start tag is not there
    call new_element(tree, tag_html, '', html_space, root)
    call append_node(tree, root, 1, 0)
    call push(b, tree, root)
    call reset_rules(b, tree)
    call build(b, tree, t, page, most_nodes)
  end subroutine parse_part

  subroutine build(b, tree, t, page, most_nodes)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    character(len=*), intent(in) :: page
    integer, intent(in), optional :: most_nodes
    integer :: most
    most = usual_most_nodes
    if (present(most_nodes)) most = most_nodes
    do
      t%allows_cdata = tree%nodes(adjusted_current(b))%space /= html_space
      call next_token(t, page)
      if (b%skips_line .and. t%kind == text_token) then
        if (t%text(1:1) == achar(10)) t%first = 2
      end if
      b%skips_line = .false.
      call use_token(b, tree, t)
      if (t%kind == last_token) return
      tree%is_cut = tree%count >= most
      if (tree%is_cut) return
    end do
  end subroutine build

  subroutine use_token(b, tree, t)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer :: rules, next
    next = again
    do while (next /= done)
      rules = next
      if (next == again) then
        b%is_fostering = .false.
        rules = b%rules
        if (is_foreign(b, tree, t)) then
          call rules_foreign(b, tree, t, next)
          if (next == done) exit
          rules = next
        end if
      end if
      select case (rules)
      case (in_body)
        call rules_in_body(b, tree, t, next)
      case (in_table:in_cell)
        call rules_of_tables(b, tree, t, rules, next)
      case default
        call rules_outside(b, tree, t, rules, next)
      end select
    end do
    b%is_fostering = .false.
    if (b%has_borrowed_head) call remove_open(b, tree, b%head)
    b%has_borrowed_head = .false.
  end subroutine use_token

  logical function is_foreign(b, tree, t)
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(in) :: tree
    type(tokenizer), intent(in) :: t
    integer :: node
    is_foreign = .false.
    if (b%depth == 0 .or. t%kind == last_token) return
    node = adjusted_current(b)
    if (tree%nodes(node)%space == html_space) return
    if (is_math_text(tree, node)) then
      if (t%kind == text_token) return
      if (t%kind == start_token .and. t%tag /= tag_mglyph .and. t%tag /= tag_malignmark) return
    end if
    if (tree%nodes(node)%space == math_space .and. tree%nodes(node)%tag == tag_annotation_xml) then
      if (t%kind == start_token .and. t%tag == tag_svg) return
    end if
    if (holds_html(tree, node) .and. (t%kind == text_token .or. t%kind == start_token)) return
    is_foreign = .true.
  end function is_foreign

  pure logical function is_math_text(tree, node)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    is_math_text = tree%nodes(node)%space == math_space .and. &
                   any(tree%nodes(node)%tag == [tag_mi, tag_mo, tag_mn, tag_ms, tag_mtext])
  end function is_math_text

  pure logical function holds_html(tree, node)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    integer :: from, to
    holds_html = .false.
    if (tree%nodes(node)%space == svg_space) then
      holds_html = any(tree%nodes(node)%tag == [tag_foreignobject, tag_desc, tag_title])
    else if (tree%nodes(node)%space == math_space .and. tree%nodes(node)%tag == tag_annotation_xml) then
      call find_attribute(tree, node, 'encoding', from, to)
      holds_html = is_same(lower(tree%text(from:to)), 'text/html') .or. &
                   is_same(lower(tree%text(from:to)), 'application/xhtml+xml')
    end if
  end function holds_html

  subroutine rules_foreign(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    next = done
    select case (t%kind)
    case (text_token)
      call text_in_foreign(b, tree, t)
    case (comment_token)
      call insert_note(b, tree, t, comment_node, 0)
    case (instruction_token)
      call insert_note(b, tree, t, instruction_node, 0)
    case (start_token)
      if (ends_foreign(t)) then
        call leave_foreign(b, tree)
        next = b%rules
      else
        call start_in_foreign(b, tree, t)
      end if
    case (end_token)
      if (t%tag == tag_br .or. t%tag == tag_p) then
        call leave_foreign(b, tree)
        next = b%rules
      else
        call end_in_foreign(b, tree, t, next)
      end if
    end select
  end subroutine rules_foreign

  subroutine text_in_foreign(b, tree, t)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    integer :: from, null
    from = t%first
    if (verify(t%text(t%first:t%last), blanks//achar(0)) > 0) b%is_frameset_ok = .false.
    do while (t%has_null)
      null = index(t%text(from:t%last), achar(0))
      if (null == 0) exit
      call insert_text(b, tree, t%text(from:from + null - 2)//achar(239)//achar(191)//achar(189))
      from = from + null
    end do
    call insert_text(b, tree, t%text(from:t%last))
  end subroutine text_in_foreign

  pure logical function ends_foreign(t)
    type(tokenizer), intent(in) :: t
    integer :: i
    ends_foreign = has_mark(t%tag, is_breakout)
    if (t%tag /= tag_font) return
    do i = 1, t%attribute_count
      associate (name => t%text(t%attributes(i)%first:t%attributes(i)%last))
        ends_foreign = ends_foreign .or. is_same(name, 'color') .or. is_same(name, 'face') .or. is_same(name, 'size')
      end associate
    end do
  end function ends_foreign

  subroutine leave_foreign(b, tree)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer :: node
    do while (b%depth > 1)
      node = current(b)
      if (tree%nodes(node)%space == html_space .or. is_math_text(tree, node) .or. holds_html(tree, node)) return
      call pop(b, tree)
    end do
  end subroutine leave_foreign

  subroutine start_in_foreign(b, tree, t)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    character(len=:), allocatable :: name
    integer :: space
    space = tree%nodes(adjusted_current(b))%space
    name = t%text(t%first:t%last)
    if (space == svg_space) call svg_name(t%text(t%first:t%last), name)
    call adjust_attributes(t, space)
    call insert_foreign(b, tree, t, name, space)
    if (t%is_closed) call pop(b, tree)
  end subroutine start_in_foreign

  subroutine end_in_foreign(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    integer, intent(out) :: next
    integer :: at
    next = done
    do at = b%depth, 2, -1
      if (same_name(tree, b%open(at), t)) then
        call pop_to(b, tree, at - 1)
        return
      end if
      if (tree%nodes(b%open(at - 1))%space == html_space) then
        next = b%rules
        return
      end if
    end do
  end subroutine end_in_foreign
end module forthtml
