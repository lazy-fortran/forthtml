! What a token does outside of the body: doctype, head, frames, templates, and the end of a page.
! Source: html.spec.whatwg.org/multipage/parsing.html#the-rules-for-parsing-tokens-in-html-content. next as in html_body_rules
module html_page_rules
  use html_body_rules, only: insert_raw
  use html_building
  use html_doctypes, only: is_quirky_name
  use html_letters, only: blanks, add_text, is_same
  use html_tag_table
  use html_tokens
  use html_trees
  implicit none
  private
  public :: rules_outside, take_blanks, reset_rules

  integer, parameter :: head_tags(10) = [tag_base, tag_basefont, tag_bgsound, tag_link, tag_meta, tag_noframes, tag_script, &
                                         tag_style, tag_template, tag_title]

contains

  subroutine rules_outside(b, tree, t, rules, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(in) :: rules
    integer, intent(out) :: next
    next = done
    if (is_note(b, tree, t, rules)) return
    select case (rules)
    case (initial)
      call rules_initial(b, tree, t, next)
    case (before_html)
      call rules_before_html(b, tree, t, next)
    case (before_head)
      call rules_before_head(b, tree, t, next)
    case (in_head)
      call rules_in_head(b, tree, t, next)
    case (in_head_noscript)
      call rules_in_noscript(b, tree, t, next)
    case (after_head)
      call rules_after_head(b, tree, t, next)
    case (in_text)
      call rules_in_text(b, tree, t, next)
    case (in_template)
      call rules_in_template(b, tree, t, next)
    case (after_body, after_after_body)
      call rules_after_body(b, tree, t, rules, next)
    case (in_frameset)
      call rules_in_frameset(b, tree, t, next)
    case (after_frameset, after_after_frameset)
      call rules_after_frameset(b, tree, t, rules, next)
    end select
  end subroutine rules_outside

  logical function is_note(b, tree, t, rules)        ! inserts a comment or an instruction, and drops a late doctype
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    integer, intent(in) :: rules
    integer :: target
    is_note = t%kind == doctype_token .and. rules /= initial
    if (t%kind /= comment_token .and. t%kind /= instruction_token) return
    is_note = .true.
    target = 0
    if (any(rules == [initial, before_html, after_after_body, after_after_frameset])) target = 1
    if (rules == after_body) target = b%open(1)
    if (t%kind == comment_token) then
      call insert_note(b, tree, t, comment_node, target)
    else
      call insert_note(b, tree, t, instruction_node, target)
    end if
  end function is_note

  ! Takes the blanks at the beginning of a text. is_all: nothing is left
  subroutine take_blanks(b, tree, t, inserts, is_all)
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    logical, intent(in) :: inserts
    logical, intent(out) :: is_all
    integer :: other
    is_all = .false.
    if (t%kind /= text_token) return
    other = verify(t%text(t%first:t%last), blanks)
    is_all = other == 0
    if (is_all) other = t%last - t%first + 2
    if (inserts) call insert_text(b, tree, t%text(t%first:t%first + other - 2))
    t%first = t%first + other - 1
  end subroutine take_blanks

  subroutine rules_initial(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    integer :: node, from
    logical :: is_all
    next = done
    call take_blanks(b, tree, t, .false., is_all)
    if (is_all) return
    b%rules = before_html
    if (t%kind /= doctype_token) then
      tree%is_quirky = b%context == 0
      next = again
      return
    end if
    node = new_node(tree, doctype_node)
    from = tree%length
    call add_text(tree%text, tree%length, t%text(1:t%n))
    tree%nodes(node)%first = from + 1
    tree%nodes(node)%last = from + t%last
    ! the names in quotes lie behind it, first the public one
    tree%nodes(node)%from = from + t%last + 1
    tree%nodes(node)%to = from + t%n
    call append_node(tree, node, 1, 0)
    tree%nodes(node)%tag = max(0, t%public(2) - t%public(1) + 1)*min(1, t%public(1))
    tree%is_quirky = t%is_quirky .or. .not. is_same(t%text(1:t%last), 'html')
    if (.not. tree%is_quirky .and. t%public(1) > 0) then
      tree%is_quirky = is_quirky_name(t%text(t%public(1):t%public(2)), t%text(max(1, t%system(1)):t%system(2)), t%system(1) > 0)
    else if (.not. tree%is_quirky) then
      tree%is_quirky = is_quirky_name('', t%text(max(1, t%system(1)):t%system(2)), t%system(1) > 0)
    end if
  end subroutine rules_initial

  logical function is_other_end(t)     ! an end tag that does nothing before the body
    type(tokenizer), intent(in) :: t
    is_other_end = t%kind == end_token .and. all(t%tag /= [tag_head, tag_body, tag_html, tag_br])
  end function is_other_end

  subroutine rules_before_html(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    integer :: node
    logical :: is_all
    next = done
    call take_blanks(b, tree, t, .false., is_all)
    if (is_all .or. is_other_end(t)) return
    call new_element(tree, tag_html, '', html_space, node)
    call append_node(tree, node, 1, 0)
    call push(b, tree, node)
    b%rules = before_head
    if (t%kind == start_token .and. t%tag == tag_html) then
      call copy_attributes(tree, node, t)
    else
      next = again
    end if
  end subroutine rules_before_html

  subroutine rules_before_head(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    logical :: is_all
    next = done
    call take_blanks(b, tree, t, .false., is_all)
    if (is_all .or. is_other_end(t)) return
    if (t%kind == start_token .and. t%tag == tag_html) then
      next = in_body
      return
    end if
    if (t%kind == start_token .and. t%tag == tag_head) then
      call insert_element(b, tree, t)
    else
      call insert_plain(b, tree, tag_head)
      next = again
    end if
    b%head = current(b)
    b%rules = in_head
  end subroutine rules_before_head

  subroutine rules_in_head(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    logical :: is_all
    next = done
    call take_blanks(b, tree, t, .true., is_all)
    if (is_all) return
    if (t%kind == start_token) then
      select case (t%tag)
      case (tag_html)
        next = in_body
      case (tag_base, tag_basefont, tag_bgsound, tag_link, tag_meta)
        call insert_element(b, tree, t)
        call pop(b, tree)
      case (tag_title)
        call insert_raw(b, tree, t, in_rcdata)
      case (tag_noframes, tag_style)
        call insert_raw(b, tree, t, in_rawtext)
      case (tag_script)
        call insert_raw(b, tree, t, in_script)
      case (tag_noscript)
        if (b%has_scripts) then
          call insert_raw(b, tree, t, in_rawtext)
        else
          call insert_element(b, tree, t)
          b%rules = in_head_noscript
        end if
      case (tag_template)
        call start_template(b, tree, t)
      case (tag_head)
        continue
      case default
        call leave_head(b, tree, next)
      end select
    else if (t%kind == end_token .and. t%tag == tag_template) then
      call end_template(b, tree)
    else if (t%kind == end_token .and. t%tag == tag_head) then
      call leave_head(b, tree, next)
      next = done
    else if (.not. is_other_end(t)) then
      call leave_head(b, tree, next)
    end if
  end subroutine rules_in_head

  subroutine leave_head(b, tree, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(out) :: next
    call pop(b, tree)
    b%rules = after_head
    next = again
  end subroutine leave_head

  subroutine start_template(b, tree, t)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    if (b%template_count == most_templates) return
    call insert_element(b, tree, t)
    call push_marker(b)
    b%is_frameset_ok = .false.
    b%rules = in_template
    b%template_count = b%template_count + 1
    b%templates(b%template_count) = in_template
  end subroutine start_template

  subroutine end_template(b, tree)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    if (.not. has_template(b, tree)) return
    call close_implied(b, tree, [integer ::], .true.)
    call pop_until(b, tree, [tag_template])
    call pop(b, tree)
    call clear_formatting(b)
    b%template_count = max(0, b%template_count - 1)
    call reset_rules(b, tree)
  end subroutine end_template

  subroutine rules_in_noscript(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    logical :: is_all
    next = done
    call take_blanks(b, tree, t, .true., is_all)
    if (is_all) return
    if (t%kind == start_token) then
      if (t%tag == tag_html) next = in_body
      if (any(t%tag == [tag_basefont, tag_bgsound, tag_link, tag_meta, tag_noframes, tag_style])) next = in_head
      if (next /= done .or. t%tag == tag_head .or. t%tag == tag_noscript) return
    else if (t%kind == end_token) then
      if (t%tag == tag_noscript) then
        call pop(b, tree)
        b%rules = in_head
        return
      end if
      if (t%tag /= tag_br) return
    end if
    call pop(b, tree)
    b%rules = in_head
    next = again
  end subroutine rules_in_noscript

  subroutine rules_after_head(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    logical :: is_all
    next = done
    call take_blanks(b, tree, t, .true., is_all)
    if (is_all) return
    if (t%kind == start_token) then
      select case (t%tag)
      case (tag_html)
        next = in_body
        return
      case (tag_body)
        call insert_element(b, tree, t)
        b%is_frameset_ok = .false.
        b%rules = in_body
        return
      case (tag_frameset)
        call insert_element(b, tree, t)
        b%rules = in_frameset
        return
      case (tag_head)
        return
      case default
        if (any(t%tag == head_tags)) then
          call push(b, tree, b%head)
          b%has_borrowed_head = .true.
          next = in_head
          return
        end if
      end select
    else if (t%kind == end_token) then
      if (t%tag == tag_template) next = in_head
      if (next == in_head .or. all(t%tag /= [tag_body, tag_html, tag_br])) return
    end if
    call insert_plain(b, tree, tag_body)
    b%is_frameset_ok = .true.
    b%rules = in_body
    next = again
  end subroutine rules_after_head

  subroutine rules_in_text(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    next = done
    if (t%kind == text_token) then
      call insert_text(b, tree, t%text(t%first:t%last))
      return
    end if
    call pop(b, tree)
    b%rules = b%earlier_rules
    if (t%kind == last_token) next = again
  end subroutine rules_in_text

  subroutine rules_in_template(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    integer :: rules
    next = done
    select case (t%kind)
    case (text_token)
      next = in_body
    case (start_token)
      if (any(t%tag == head_tags)) then
        next = in_head
        return
      end if
      rules = in_body
      if (any(t%tag == [tag_caption, tag_colgroup, tag_tbody, tag_tfoot, tag_thead])) rules = in_table
      if (t%tag == tag_col) rules = in_column_group
      if (t%tag == tag_tr) rules = in_table_body
      if (t%tag == tag_td .or. t%tag == tag_th) rules = in_row
      b%templates(max(1, b%template_count)) = rules
      b%rules = rules
      next = again
    case (end_token)
      if (t%tag == tag_template) next = in_head
    case (last_token)
      if (.not. has_template(b, tree)) return
      call pop_until(b, tree, [tag_template])
      call pop(b, tree)
      call clear_formatting(b)
      b%template_count = max(0, b%template_count - 1)
      call reset_rules(b, tree)
      next = again
    end select
  end subroutine rules_in_template

  subroutine rules_after_body(b, tree, t, rules, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(in) :: rules
    integer, intent(out) :: next
    next = done
    if (t%kind == last_token) return
    if (t%kind == text_token) then
      next = in_body
      if (verify(t%text(t%first:t%last), blanks) == 0) return
    else if (t%kind == start_token .and. t%tag == tag_html) then
      next = in_body
      return
    else if (t%kind == end_token .and. t%tag == tag_html .and. rules == after_body) then
      if (b%context == 0) b%rules = after_after_body
      return
    end if
    b%rules = in_body
    next = again
  end subroutine rules_after_body

  subroutine insert_blanks(b, tree, t) ! of a text whose other signs do not count
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    integer :: i
    do i = t%first, t%last
      if (scan(t%text(i:i), blanks) > 0) call insert_text(b, tree, t%text(i:i))
    end do
  end subroutine insert_blanks

  subroutine rules_in_frameset(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    next = done
    if (t%kind == text_token) then
      call insert_blanks(b, tree, t)
    else if (t%kind == start_token) then
      if (t%tag == tag_html) next = in_body
      if (t%tag == tag_noframes) next = in_head
      if (t%tag == tag_frameset .or. t%tag == tag_frame) call insert_element(b, tree, t)
      if (t%tag == tag_frame) call pop(b, tree)
    else if (t%kind == end_token .and. t%tag == tag_frameset) then
      if (b%depth < 2) return
      call pop(b, tree)
      if (b%context == 0 .and. .not. is_html(tree, current(b), tag_frameset)) b%rules = after_frameset
    end if
  end subroutine rules_in_frameset

  subroutine rules_after_frameset(b, tree, t, rules, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(in) :: rules
    integer, intent(out) :: next
    next = done
    if (t%kind == text_token) then
      call insert_blanks(b, tree, t)
    else if (t%kind == start_token) then
      if (t%tag == tag_html) next = in_body
      if (t%tag == tag_noframes) next = in_head
    else if (t%kind == end_token .and. t%tag == tag_html .and. rules == after_frameset) then
      b%rules = after_after_frameset
    end if
  end subroutine rules_after_frameset

  subroutine reset_rules(b, tree)      ! according to the open elements
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(in) :: tree
    integer :: at, node
    b%rules = in_body
    do at = b%depth, 1, -1
      node = b%open(at)
      if (at == 1 .and. b%context > 0) node = b%context
      if (tree%nodes(node)%space /= html_space) cycle
      select case (tree%nodes(node)%tag)
      case (tag_td, tag_th)
        if (at == 1) cycle
        b%rules = in_cell
      case (tag_tr)
        b%rules = in_row
      case (tag_tbody, tag_thead, tag_tfoot)
        b%rules = in_table_body
      case (tag_caption)
        b%rules = in_caption
      case (tag_colgroup)
        b%rules = in_column_group
      case (tag_table)
        b%rules = in_table
      case (tag_template)
        b%rules = in_template
        if (b%template_count > 0) b%rules = b%templates(b%template_count)
      case (tag_head)
        if (at == 1) cycle
        b%rules = in_head
      case (tag_body)
        b%rules = in_body
      case (tag_frameset)
        b%rules = in_frameset
      case (tag_html)
        b%rules = after_head
        if (b%head == 0) b%rules = before_head
      case default
        cycle
      end select
      return
    end do
  end subroutine reset_rules
end module html_page_rules
