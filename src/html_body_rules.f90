! What a token does in the body of a page.
! Source: html.spec.whatwg.org/multipage/parsing.html#parsing-main-inbody
! next: done, again (the token goes through the present rules once more), or the rules that treat it now without becoming the
! present ones
module html_body_rules
  use html_building
  use html_letters, only: is_same, lower, blanks
  use html_tag_table
  use html_tokens
  use html_trees
  implicit none
  private
  public :: rules_in_body, insert_raw, is_hidden_input

  integer, parameter :: headings(6) = [tag_h1, tag_h2, tag_h3, tag_h4, tag_h5, tag_h6]

contains

  subroutine rules_in_body(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(out) :: next
    next = done
    select case (t%kind)
    case (text_token)
      call text_in_body(b, tree, t)
    case (comment_token)
      call insert_note(b, tree, t, comment_node, 0)
    case (instruction_token)
      call insert_note(b, tree, t, instruction_node, 0)
    case (start_token)
      if (has_mark(t%tag, is_block)) then
        call close_p(b, tree)
        call insert_element(b, tree, t)
      else if (has_mark(t%tag, is_formatting)) then
        call start_formatting(b, tree, t)
      else
        call start_in_body(b, tree, t, next)
      end if
    case (end_token)
      call end_in_body(b, tree, t, next)
    case (last_token)
      if (b%template_count > 0) next = in_template
    end select
  end subroutine rules_in_body

  subroutine text_in_body(b, tree, t)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    integer :: from, null
    if (t%last < t%first) return
    if (t%has_null) then
      if (verify(t%text(t%first:t%last), achar(0)) == 0) return
    end if
    call reconstruct(b, tree)
    if (b%is_frameset_ok) then
      if (verify(t%text(t%first:t%last), blanks//achar(0)) > 0) b%is_frameset_ok = .false.
    end if
    from = t%first
    do while (t%has_null)
      null = index(t%text(from:t%last), achar(0))
      if (null == 0) exit
      call insert_text(b, tree, t%text(from:from + null - 2))
      from = from + null
    end do
    call insert_text(b, tree, t%text(from:t%last))
  end subroutine text_in_body

  subroutine insert_raw(b, tree, t, state)           ! an element that holds only text
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(in) :: state
    call insert_element(b, tree, t)
    t%state = state
    t%raw_name = trim(tag_names(t%tag))
    b%earlier_rules = b%rules
    b%rules = in_text
  end subroutine insert_raw

  subroutine start_formatting(b, tree, t)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    integer :: at, node
    if (t%tag == tag_a) then
      at = find_formatting(b, tree, tag_a)
      if (at > 0) then
        node = b%formatting(at)
        call adopt(b, tree, t)
        call remove_formatting(b, node)
        call remove_open(b, tree, node)
      end if
    end if
    call reconstruct(b, tree)
    if (t%tag == tag_nobr) then
      if (find_open(b, tree, [tag_nobr], in_scope) > 0) then
        call adopt(b, tree, t)
        call reconstruct(b, tree)
      end if
    end if
    call insert_element(b, tree, t)
    call push_formatting(b, tree)
  end subroutine start_formatting

  subroutine start_in_body(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(inout) :: next
    select case (t%tag)
    case (tag_html)
      if (.not. has_template(b, tree)) call copy_attributes(tree, b%open(1), t)
    case (tag_base, tag_basefont, tag_bgsound, tag_link, tag_meta, tag_noframes, tag_script, tag_style, tag_template, tag_title)
      next = in_head
    case (tag_body)
      if (.not. has_body(b, tree) .or. has_template(b, tree)) return
      b%is_frameset_ok = .false.
      call copy_attributes(tree, b%open(2), t)
    case (tag_frameset)
      if (.not. has_body(b, tree) .or. .not. b%is_frameset_ok) return
      call remove_node(tree, b%open(2))
      call pop_to(b, tree, 1)
      call insert_element(b, tree, t)
      b%rules = in_frameset
    case (tag_image)
      t%tag = tag_img
      next = again
    case (tag_caption, tag_col, tag_colgroup, tag_frame, tag_head, tag_tbody, tag_td, tag_tfoot, tag_th, tag_thead, tag_tr)
      continue
    case default
      call start_block(b, tree, t)
    end select
  end subroutine start_in_body

  subroutine start_block(b, tree, t)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer :: at
    select case (t%tag)
    case (tag_h1, tag_h2, tag_h3, tag_h4, tag_h5, tag_h6)
      call close_p(b, tree)
      if (is_one_of(tree, current(b), headings)) call pop(b, tree)
      call insert_element(b, tree, t)
    case (tag_pre, tag_listing)
      call close_p(b, tree)
      call insert_element(b, tree, t)
      b%skips_line = .true.
      b%is_frameset_ok = .false.
    case (tag_form)
      if (b%form > 0 .and. .not. is_in_template(b, tree)) return
      call close_p(b, tree)
      call insert_element(b, tree, t)
      if (.not. is_in_template(b, tree)) b%form = current(b)
    case (tag_li, tag_dd, tag_dt)
      call start_item(b, tree, t)
    case (tag_plaintext)
      call close_p(b, tree)
      call insert_element(b, tree, t)
      t%state = in_plaintext
    case (tag_button)
      at = find_open(b, tree, [tag_button], in_scope)
      if (at > 0) call pop_to(b, tree, at - 1)
      call start_ordinary(b, tree, t)
      b%is_frameset_ok = .false.
    case (tag_applet, tag_marquee, tag_object)
      call start_ordinary(b, tree, t)
      call push_marker(b)
      b%is_frameset_ok = .false.
    case (tag_table)
      if (.not. tree%is_quirky) call close_p(b, tree)
      call insert_element(b, tree, t)
      b%is_frameset_ok = .false.
      b%rules = in_table
    case default
      call start_raw(b, tree, t)
    end select
  end subroutine start_block

  subroutine start_raw(b, tree, t)     ! elements whose content is text
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    select case (t%tag)
    case (tag_textarea)
      call insert_raw(b, tree, t, in_rcdata)
      b%skips_line = .true.
      b%is_frameset_ok = .false.
    case (tag_xmp)
      call close_p(b, tree)
      call reconstruct(b, tree)
      b%is_frameset_ok = .false.
      call insert_raw(b, tree, t, in_rawtext)
    case (tag_iframe)
      b%is_frameset_ok = .false.
      call insert_raw(b, tree, t, in_rawtext)
    case (tag_noembed)
      call insert_raw(b, tree, t, in_rawtext)
    case (tag_noscript)
      if (b%has_scripts) then
        call insert_raw(b, tree, t, in_rawtext)
      else
        call start_ordinary(b, tree, t)
      end if
    case default
      call start_small(b, tree, t)
    end select
  end subroutine start_raw

  subroutine start_ordinary(b, tree, t)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    call reconstruct(b, tree)
    call insert_element(b, tree, t)
  end subroutine start_ordinary

  subroutine start_small(b, tree, t)   ! elements without content, SVG and MathML
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer :: select_at
    select case (t%tag)
    case (tag_area, tag_br, tag_embed, tag_img, tag_keygen, tag_wbr)
      call start_ordinary(b, tree, t)
      call pop(b, tree)
      b%is_frameset_ok = .false.
    case (tag_input)
      if (is_in_select(b, tree)) return
      select_at = find_open(b, tree, [tag_select], in_scope)
      if (select_at > 0) call pop_to(b, tree, select_at - 1)
      call start_ordinary(b, tree, t)
      call pop(b, tree)
      if (.not. is_hidden_input(t)) b%is_frameset_ok = .false.
    case (tag_param, tag_source, tag_track)
      call insert_element(b, tree, t)
      call pop(b, tree)
    case (tag_hr)
      call close_p(b, tree)
      if (find_open(b, tree, [tag_select], in_scope) > 0) call close_implied(b, tree, [integer ::], .false.)
      call insert_element(b, tree, t)
      call pop(b, tree)
      b%is_frameset_ok = .false.
    case (tag_math)
      call start_foreign(b, tree, t, math_space)
    case (tag_svg)
      call start_foreign(b, tree, t, svg_space)
    case default
      call start_choice(b, tree, t)
    end select
  end subroutine start_small

  subroutine start_choice(b, tree, t)  ! lists to choose from, ruby and all others
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer :: select_at
    select case (t%tag)
    case (tag_select)
      if (is_in_select(b, tree)) return
      select_at = find_open(b, tree, [tag_select], in_scope)
      if (select_at > 0) then
        call pop_to(b, tree, select_at - 1)
        return
      end if
      call start_ordinary(b, tree, t)
      b%is_frameset_ok = .false.
    case (tag_option, tag_optgroup)
      if (find_open(b, tree, [tag_select], in_scope) > 0) then
        if (t%tag == tag_option) then
          call close_implied(b, tree, [tag_optgroup], .false.)
        else
          call close_implied(b, tree, [integer ::], .false.)
        end if
      else if (is_html(tree, current(b), tag_option)) then
        call pop(b, tree)
      end if
      call start_ordinary(b, tree, t)
    case (tag_rb, tag_rtc)
      if (find_open(b, tree, [tag_ruby], in_scope) > 0) call close_implied(b, tree, [integer ::], .false.)
      call insert_element(b, tree, t)
    case (tag_rp, tag_rt)
      if (find_open(b, tree, [tag_ruby], in_scope) > 0) call close_implied(b, tree, [tag_rtc], .false.)
      call insert_element(b, tree, t)
    case default
      call start_ordinary(b, tree, t)
    end select
  end subroutine start_choice

  subroutine start_foreign(b, tree, t, space)
    use html_foreign, only: adjust_attributes
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(in) :: space
    call reconstruct(b, tree)
    call adjust_attributes(t, space)
    call insert_foreign(b, tree, t, '', space)
    if (t%is_closed) call pop(b, tree)
  end subroutine start_foreign

  pure logical function is_in_select(b, tree)        ! the content of a select element is read alone
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(in) :: tree
    is_in_select = .false.
    if (b%context > 0) is_in_select = is_html(tree, b%context, tag_select)
  end function is_in_select

  pure logical function is_hidden_input(t)
    type(tokenizer), intent(in) :: t
    integer :: i
    is_hidden_input = .false.
    do i = 1, t%attribute_count
      associate (a => t%attributes(i))
        if (is_same(t%text(a%first:a%last), 'type')) is_hidden_input = is_same(lower(t%text(a%from:a%to)), 'hidden')
      end associate
    end do
  end function is_hidden_input

  pure logical function has_body(b, tree)            ! as the second open element
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(in) :: tree
    has_body = .false.
    if (b%depth > 1) has_body = is_html(tree, b%open(2), tag_body)
  end function has_body

  subroutine start_item(b, tree, t)    ! li, dd or dt closes the item before it
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    integer :: at, node
    b%is_frameset_ok = .false.
    do at = b%depth, 2, -1
      node = b%open(at)
      if (is_html(tree, node, tag_li) .and. t%tag == tag_li) exit
      if (is_one_of(tree, node, [tag_dd, tag_dt]) .and. t%tag /= tag_li) exit
      if (is_one_of(tree, node, [tag_address, tag_div, tag_p])) cycle
      if (is_special_node(tree, node)) then
        call close_p(b, tree)
        call insert_element(b, tree, t)
        return
      end if
    end do
    if (at > 1) call pop_to(b, tree, at - 1)
    call close_p(b, tree)
    call insert_element(b, tree, t)
  end subroutine start_item

  pure logical function is_special_node(tree, node)
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    if (tree%nodes(node)%space == html_space) then
      is_special_node = has_mark(tree%nodes(node)%tag, is_special)
    else
      is_special_node = is_scope_end(tree, node, in_scope)
    end if
  end function is_special_node

  subroutine end_in_body(b, tree, t, next)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(inout) :: t
    integer, intent(inout) :: next
    integer :: at
    if (has_mark(t%tag, is_formatting)) then
      call adopt(b, tree, t)
      return
    end if
    select case (t%tag)
    case (tag_template)
      next = in_head
      return
    case (tag_body, tag_html)
      if (find_open(b, tree, [tag_body], in_scope) == 0) return
      b%rules = after_body
      if (t%tag == tag_html) next = again
      return
    case (tag_form)
      call end_form(b, tree)
      return
    case (tag_p)
      if (find_open(b, tree, [tag_p], in_button_scope) == 0) call insert_plain(b, tree, tag_p)
      call close_p(b, tree)
      return
    case (tag_br)
      t%attribute_count = 0
      t%kind = start_token
      next = again
      return
    case (tag_li)
      at = find_open(b, tree, [tag_li], in_list_scope)
    case (tag_h1, tag_h2, tag_h3, tag_h4, tag_h5, tag_h6)
      at = find_open(b, tree, headings, in_scope)
    case default
      if (.not. has_mark(t%tag, is_block) .and. &
          .not. any(t%tag == [tag_button, tag_listing, tag_pre, tag_select, tag_dd, tag_dt, tag_applet, tag_marquee, &
                              tag_object])) then
        call end_ordinary(b, tree, t)
        return
      end if
      at = find_open(b, tree, [t%tag], in_scope)
    end select
    if (at == 0) return
    call pop_to(b, tree, at - 1)
    if (any(t%tag == [tag_applet, tag_marquee, tag_object])) call clear_formatting(b)
  end subroutine end_in_body

  subroutine end_form(b, tree)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    integer :: node, at
    if (is_in_template(b, tree)) then
      at = find_open(b, tree, [tag_form], in_scope)
      if (at > 0) call pop_to(b, tree, at - 1)
      return
    end if
    node = b%form
    b%form = 0
    if (node == 0) return
    if (.not. is_node_in_scope(b, tree, node)) return
    call close_implied(b, tree, [integer ::], .false.)
    call remove_open(b, tree, node)
  end subroutine end_form

  pure logical function is_node_in_scope(b, tree, node)
    type(tree_builder), intent(in) :: b
    type(html_tree), intent(in) :: tree
    integer, intent(in) :: node
    integer :: at
    is_node_in_scope = .true.
    do at = b%depth, 1, -1
      if (b%open(at) == node) return
      if (is_scope_end(tree, b%open(at), in_scope)) exit
    end do
    is_node_in_scope = .false.
  end function is_node_in_scope

  subroutine end_ordinary(b, tree, t)
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    integer :: at
    do at = b%depth, 2, -1
      if (tree%nodes(b%open(at))%space == html_space) then
        if (same_name(tree, b%open(at), t)) then
          call pop_to(b, tree, at - 1)
          return
        end if
      end if
      if (is_special_node(tree, b%open(at))) return
    end do
  end subroutine end_ordinary

  subroutine adopt(b, tree, t)         ! end tags of formatting elements in a wrong order: the adoption agency algorithm
    use html_adoption, only: adoption_agency
    type(tree_builder), intent(inout) :: b
    type(html_tree), intent(inout) :: tree
    type(tokenizer), intent(in) :: t
    logical :: is_ordinary
    call adoption_agency(b, tree, t%tag, is_ordinary)
    if (is_ordinary) call end_ordinary(b, tree, t)
  end subroutine adopt
end module html_body_rules
