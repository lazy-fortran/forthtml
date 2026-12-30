! The tree of a formula as a line of plain text: x² + α₁ ≤ (a + b)/2
module tex_plain
  use html_writing, only: add, html_text
  use tex_alphabets, only: code_at, write_letters
  use tex_trees
  implicit none
  private
  public :: write_plain

  character(len=*), parameter :: raised_signs = '0123456789+−=()abcdefghijklmnoprstuvwxyz'// &
    'ABDEGHIJKLMNOPRTUVWβγδθφχ′″‴∗'
  character(len=*), parameter :: raised = '⁰¹²³⁴⁵⁶⁷⁸⁹⁺⁻⁼⁽⁾ᵃᵇᶜᵈᵉᶠᵍ'// &
    'ʰⁱʲᵏˡᵐⁿᵒᵖʳˢᵗᵘᵛʷˣʸᶻᴬᴮᴰᴱᴳᴴᴵᴶᴷ'// &
    'ᴸᴹᴺᴼᴾᴿᵀᵁⱽᵂᵝᵞᵟᶿᵠᵡ′″‴*'
  character(len=*), parameter :: lowered_signs = '0123456789+−=()aehijklmnoprstuvxβγρφχ'
  character(len=*), parameter :: lowered = '₀₁₂₃₄₅₆₇₈₉₊₋₌₍₎'// &
    'ₐₑₕᵢⱼₖₗₘₙₒₚᵣₛₜᵤᵥₓᵦᵧᵨᵩᵪ'

contains

  recursive subroutine write_plain(tree, node, out)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    integer :: length, base, mark
    character(len=:), allocatable :: letters
    associate (n => tree%nodes(node))
      select case (n%kind)
      case (a_letter)
        if (n%alphabet == is_double) then
          allocate (character(len=4*(n%last - n%first + 1)) :: letters)
          call write_letters(tree, node, letters, length)
          call add(out, letters(1:length))
        else
          call add(out, node_text(tree, node))
        end if
      case (a_name, a_number, a_sign, some_words)
        call add(out, node_text(tree, node))
      case (a_space)
        if (n%how >= 3) call add_blank(out)
      case (a_fraction)
        call write_fraction(tree, node, out)
      case (a_root)
        call write_root(tree, node, out)
      case (a_script)
        call write_script(tree, node, out)
      case (an_accent)
        base = n%child
        mark = tree%nodes(base)%next
        length = out%length
        call write_plain(tree, base, out)
        if (letters_in(out%bytes(length + 1:out%length)) == 1) call add(out, combining(node_text(tree, mark)))
      case (a_grid)
        call write_grid(tree, node, out)
      case (hidden)
        if (n%how >= 3) call write_children(tree, node, out)
      case default
        call write_children(tree, node, out)
      end select
    end associate
  end subroutine write_plain

  recursive subroutine write_children(tree, node, out)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    integer :: child, next
    character(len=1) :: before, class, behind
    before = ' '
    child = tree%nodes(node)%child
    if (tree%nodes(node)%kind == a_cell .and. tree%nodes(node)%is_tight) before = 'o'
    do while (child > 0)
      associate (n => tree%nodes(child))
        class = n%class
        next = n%next
        behind = ' '
        if (next > 0) behind = tree%nodes(next)%class
        if (class == 'b' .and. (scan(' br(,Sn', before) > 0 .or. scan(' r),', behind) > 0)) class = 'o'
        if (is_tight(tree, child)) class = merge('n', 'o', class == 'n')
        if (scan(class, 'brnS') > 0 .and. scan(before, ' (') == 0) call add_blank(out)
        call write_plain(tree, child, out)
        if (next > 0 .and. (scan(class, 'br,S') > 0 .or. (class == 'n' .and. scan(behind, '(i)') == 0))) call add_blank(out)
        if (n%kind /= a_space) before = class
        child = next
      end associate
    end do
  end subroutine write_children

  pure logical function is_tight(tree, node)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    integer :: base
    base = node
    do while (tree%nodes(base)%kind == a_script)
      base = tree%nodes(base)%child
    end do
    is_tight = tree%nodes(base)%is_tight
  end function is_tight

  subroutine add_blank(out)
    type(html_text), intent(inout) :: out
    if (out%length == 0) return
    if (scan(out%bytes(out%length:out%length), ' ('//new_line('a')) == 0) call add(out, ' ')
  end subroutine add_blank

  recursive subroutine write_part(tree, node, out)   ! in brackets if it is more than one thing
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    character(len=:), allocatable :: text
    integer :: from
    from = out%length
    call write_plain(tree, node, out)
    text = out%bytes(from + 1:out%length)
    if (is_one(text)) return
    out%length = from
    call add(out, '('//text//')')
  end subroutine write_part

  pure logical function is_one(text)
    character(len=*), intent(in) :: text
    integer :: i, depth
    is_one = scan(text, ' +*/=<>(),') == 0 .and. index(text, '−') == 0 .and. index(text, '×') == 0
    if (is_one .or. len(text) < 2) return
    if (text(1:1) /= '(' .or. text(len(text):) /= ')') return
    depth = 0
    do i = 1, len(text) - 1
      if (text(i:i) == '(') depth = depth + 1
      if (text(i:i) == ')') depth = depth - 1
      if (depth == 0) return
    end do
    is_one = .true.
  end function is_one

  recursive subroutine write_fraction(tree, node, out)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    integer :: above
    above = tree%nodes(node)%child
    if (tree%nodes(node)%how == 1) then
      call write_plain(tree, above, out)
      call add(out, ' over ')
      call write_plain(tree, tree%nodes(above)%next, out)
    else
      call write_part(tree, above, out)
      call add(out, '/')
      call write_part(tree, tree%nodes(above)%next, out)
    end if
  end subroutine write_fraction

  recursive subroutine write_root(tree, node, out)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    integer :: inner, order
    inner = tree%nodes(node)%child
    order = tree%nodes(inner)%next
    if (order > 0) call write_moved(tree, order, out, raised_signs, raised, '')
    call add(out, '√')
    call write_part(tree, inner, out)
  end subroutine write_root

  recursive subroutine write_script(tree, node, out)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    integer :: base, below, above
    base = tree%nodes(node)%child
    below = tree%nodes(base)%next
    above = tree%nodes(below)%next
    if (tree%nodes(base)%kind == a_fraction) then
      call write_part(tree, base, out)
    else
      call write_plain(tree, base, out)
    end if
    if (tree%nodes(below)%kind /= an_end) call write_moved(tree, below, out, lowered_signs, lowered, '_')
    if (tree%nodes(above)%kind /= an_end) call write_moved(tree, above, out, raised_signs, raised, '^')
  end subroutine write_script

  recursive subroutine write_moved(tree, node, out, signs, moved, mark)    ! x², or e^(iωt) if one of the signs is missing
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    character(len=*), intent(in) :: signs, moved, mark
    character(len=:), allocatable :: text
    integer :: from, at, code, bytes, place
    from = out%length
    call write_plain(tree, node, out)
    text = out%bytes(from + 1:out%length)
    out%length = from
    at = 1
    do while (at <= len(text))
      call code_at(text(at:), code, bytes)
      place = index(signs, text(at:at + bytes - 1))
      if (place == 0) exit
      call add(out, letter_number(moved, letters_in(signs(1:place - 1)) + 1))
      at = at + bytes
    end do
    if (at > len(text)) return
    out%length = from
    call add(out, mark)
    if (letters_in(text) == 1) then
      call add(out, text)
    else if (is_one(text) .and. text(1:1) == '(') then
      call add(out, text)
    else
      call add(out, '('//text//')')
    end if
  end subroutine write_moved

  pure integer function letters_in(text)
    character(len=*), intent(in) :: text
    integer :: i
    letters_in = count([(iand(ichar(text(i:i)), 192) /= 128, i=1, len(text))])
  end function letters_in

  pure function letter_number(text, number) result(letter)
    character(len=*), intent(in) :: text
    integer, intent(in) :: number
    character(len=:), allocatable :: letter
    integer :: at, i, code, bytes
    at = 1
    do i = 1, number
      call code_at(text(at:), code, bytes)
      if (i < number) at = at + bytes
    end do
    letter = text(at:at + bytes - 1)
  end function letter_number

  pure function combining(mark) result(sign)         ! with the letter before it, empty: there is none
    character(len=*), intent(in) :: mark
    character(len=:), allocatable :: sign
    character(len=*), parameter :: marks = 'ˆ˜¯˙¨ˇ˘´˚', signs = '̂̃̄̇̈̌̆́̊'
    integer :: at
    sign = ''
    if (mark == '⃗' .or. mark == '̂' .or. mark == '̃') sign = mark
    if (mark == '`') sign = '̀'
    if (mark == '‾') sign = '̄'
    if (len(mark) /= 2 .or. sign /= '') return
    at = index(marks, mark)
    if (at > 0) sign = signs(at:at + 1)
  end function combining

  recursive subroutine write_grid(tree, node, out)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    integer :: line, cell
    line = tree%nodes(node)%child
    do while (line > 0)
      cell = tree%nodes(line)%child
      do while (cell > 0)
        call write_children(tree, cell, out)
        cell = tree%nodes(cell)%next
        if (cell > 0 .and. tree%nodes(node)%how /= grid_pairs) call add(out, ', ')
        if (cell > 0 .and. tree%nodes(node)%how == grid_pairs) call add_blank(out)
      end do
      line = tree%nodes(line)%next
      if (line > 0) call add(out, '; ')
    end do
  end subroutine write_grid
end module tex_plain
