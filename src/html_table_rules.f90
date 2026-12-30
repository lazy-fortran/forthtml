! What a token does in a table. Source: html.spec.whatwg.org/multipage/parsing.html#parsing-main-intable. next as in
! html_body_rules
module html_table_rules
  use html_body_rules, only: is_hidden_input
  use html_building
  use html_letters, only: blanks
  use html_page_rules, only: take_blanks, reset_rules
  use html_tag_table
  use html_tokens
  use html_trees
  implicit none
  private
  public :: rules_of_tables

  integer, parameter :: groups(3) = [tag_tbody, tag_tfoot, tag_thead], cells(2) = [tag_td, tag_th]
  integer, parameter :: columns(3) = [tag_caption, tag_col, tag_colgroup]

contains

  subroutine rules_of_tables(b, tree, t, rules, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(in) :: rules
    integer, intent(out) :: next
    next = done
    select case (rules)
    case (in_table)
      call rules_in_table(b, tree, t, next)
    case (in_caption)
      call rules_in_caption(b, tree, t, next)
    case (in_column_group)
      call rules_in_columns(b, tree, t, next)
    case (in_table_body)
      call rules_in_group(b, tree, t, next)
    case (in_row)
      call rules_in_row(b, tree, t, next)
    case (in_cell)
      call rules_in_cell(b, tree, t, next)
    end select
  end subroutine rules_of_tables

  subroutine clear_to(b, tree, tags)   ! closes what lies within one of the elements
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: tags(:)
    call pop_until(b, tree, [tags, tag_template])
  end subroutine clear_to

  subroutine rules_in_table(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    integer :: at
    next = done
    select case (t%kind)
    case (text_token)
      call text_in_table(b, tree, t, next)
      return
    case (comment_token)
      call insert_note(b, tree, t, comment_node, 0)
      return
    case (instruction_token)
      call insert_note(b, tree, t, instruction_node, 0)
      return
    case (doctype_token)
      return
    case (last_token)
      next = in_body
      return
    case (start_token)
      call start_in_table(b, tree, t, next)
    case (end_token)
      if (t%tag == tag_table) then
        at = find_open(b, tree, [tag_table], in_table_scope)
        if (at > 0) then
          call pop_to(b, tree, at - 1)
          call reset_rules(b, tree)
        end if
        return
      end if
      if (any(t%tag == [tag_body, tag_html, tag_tr, columns, groups, cells])) return
      next = in_body
      if (t%tag == tag_template) next = in_head
    end select
    if (next == in_body) b%is_fostering = .true.
  end subroutine rules_in_table

  subroutine text_in_table(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    integer, intent(out) :: next
    next = in_body
    if (is_one_of(tree, current(b), [tag_table, tag_template, tag_tr, groups])) then
      if (verify(t%text(t%first:t%last), blanks) == 0) then
        call insert_text(b, tree, t%text(t%first:t%last))
        next = done
        return
      end if
    end if
    b%is_fostering = .true.
  end subroutine text_in_table

  subroutine start_in_table(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    integer :: at
    next = done
    select case (t%tag)
    case (tag_caption, tag_colgroup, tag_tbody, tag_tfoot, tag_thead)
      call clear_to(b, tree, [tag_table])
      if (t%tag == tag_caption) call push_marker(b)
      call insert_element(b, tree, t)
      b%rules = in_table_body
      if (t%tag == tag_caption) b%rules = in_caption
      if (t%tag == tag_colgroup) b%rules = in_column_group
    case (tag_col)
      call clear_to(b, tree, [tag_table])
      call insert_plain(b, tree, tag_colgroup)
      b%rules = in_column_group
      next = again
    case (tag_td, tag_th, tag_tr)
      call clear_to(b, tree, [tag_table])
      call insert_plain(b, tree, tag_tbody)
      b%rules = in_table_body
      next = again
    case (tag_table)
      at = find_open(b, tree, [tag_table], in_table_scope)
      if (at == 0) return
      call pop_to(b, tree, at - 1)
      call reset_rules(b, tree)
      next = again
    case (tag_style, tag_script, tag_template)
      next = in_head
    case (tag_input)
      next = in_body
      if (.not. is_hidden_input(t)) return
      next = done
      call insert_element(b, tree, t)
      call pop(b, tree)
    case (tag_form)
      if (b%form > 0 .and. .not. is_in_template(b, tree)) return
      call insert_element(b, tree, t)
      if (.not. is_in_template(b, tree)) b%form = current(b)
      call pop(b, tree)
    case default
      next = in_body
    end select
  end subroutine start_in_table

  subroutine rules_in_caption(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    integer :: at
    logical :: is_end, is_other
    next = done
    is_end = t%kind == end_token .and. t%tag == tag_caption
    is_other = t%kind == end_token .and. t%tag == tag_table
    if (t%kind == start_token) is_other = any(t%tag == [tag_tr, columns, groups, cells])
    if (is_end .or. is_other) then
      at = find_open(b, tree, [tag_caption], in_table_scope)
      if (at == 0) return
      call pop_to(b, tree, at - 1)
      call clear_formatting(b)
      b%rules = in_table
      if (is_other) next = again
      return
    end if
    if (t%kind == end_token .and. any(t%tag == [tag_body, tag_html, tag_tr, columns, groups, cells])) return
    next = in_body
  end subroutine rules_in_caption

  subroutine rules_in_columns(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    logical :: is_all
    next = done
    call take_blanks(b, tree, t, .true., is_all)
    if (is_all .or. t%kind == doctype_token) return
    select case (t%kind)
    case (comment_token, instruction_token, last_token)
      next = in_body
      return
    case (start_token)
      if (t%tag == tag_html) next = in_body
      if (t%tag == tag_template) next = in_head
      if (t%tag == tag_col) then
        call insert_element(b, tree, t)
        call pop(b, tree)
        return
      end if
      if (next /= done) return
    case (end_token)
      if (t%tag == tag_template) next = in_head
      if (next == in_head .or. t%tag == tag_col) return
    end select
    if (.not. is_html(tree, current(b), tag_colgroup)) return
    call pop(b, tree)
    b%rules = in_table
    if (t%kind == end_token .and. t%tag == tag_colgroup) return
    next = again
  end subroutine rules_in_columns

  subroutine rules_in_group(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    logical :: is_other
    next = in_table
    is_other = t%kind == end_token .and. t%tag == tag_table
    if (t%kind == start_token) then
      if (t%tag == tag_tr .or. any(t%tag == cells)) then
        next = done
        call clear_to(b, tree, groups)
        b%rules = in_row
        if (t%tag == tag_tr) then
          call insert_element(b, tree, t)
        else
          call insert_plain(b, tree, tag_tr)
          next = again
        end if
        return
      end if
      is_other = any(t%tag == [columns, groups])
    else if (t%kind == end_token) then
      if (any(t%tag == groups)) then
        next = done
        if (find_open(b, tree, [t%tag], in_table_scope) > 0) call leave(b, tree, groups, in_table)
        return
      end if
      if (any(t%tag == [tag_body, tag_html, tag_tr, columns, cells])) next = done
    end if
    if (.not. is_other) return
    next = done
    if (find_open(b, tree, groups, in_table_scope) == 0) return
    call leave(b, tree, groups, in_table)
    next = again
  end subroutine rules_in_group

  subroutine leave(b, tree, tags, rules)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer, intent(in) :: tags(:), rules
    call clear_to(b, tree, tags)
    call pop(b, tree)
    b%rules = rules
  end subroutine leave

  subroutine rules_in_row(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    logical :: is_other
    next = in_table
    is_other = .false.
    if (t%kind == start_token) then
      if (any(t%tag == cells)) then
        next = done
        call clear_to(b, tree, [tag_tr])
        call insert_element(b, tree, t)
        b%rules = in_cell
        call push_marker(b)
        return
      end if
      is_other = any(t%tag == [tag_tr, columns, groups])
    else if (t%kind == end_token) then
      if (any(t%tag == [tag_body, tag_html, columns, cells])) next = done
      if (t%tag == tag_tr) then
        next = done
        if (find_open(b, tree, [tag_tr], in_table_scope) > 0) call leave(b, tree, [tag_tr], in_table_body)
        return
      end if
      is_other = t%tag == tag_table
      if (any(t%tag == groups)) then
        next = done
        is_other = find_open(b, tree, [t%tag], in_table_scope) > 0
      end if
    end if
    if (.not. is_other) return
    next = done
    if (find_open(b, tree, [tag_tr], in_table_scope) == 0) return
    call leave(b, tree, [tag_tr], in_table_body)
    next = again
  end subroutine rules_in_row

  subroutine rules_in_cell(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    integer :: at
    next = in_body
    if (t%kind == end_token) then
      if (any(t%tag == [tag_body, tag_html, columns])) next = done
      if (.not. any(t%tag == [cells, tag_table, tag_tr, groups])) return
      next = done
      at = find_open(b, tree, [t%tag], in_table_scope)
      if (at == 0) return
      if (any(t%tag == cells)) then
        call pop_to(b, tree, at - 1)
        call clear_formatting(b)
        b%rules = in_row
        return
      end if
    else if (t%kind == start_token) then
      if (.not. any(t%tag == [tag_tr, columns, groups, cells])) return
    else
      return
    end if
    next = again
    at = find_open(b, tree, cells, in_table_scope)
    if (at > 0) call pop_to(b, tree, at - 1)
    call clear_formatting(b)
    b%rules = in_row
  end subroutine rules_in_cell
end module html_table_rules
