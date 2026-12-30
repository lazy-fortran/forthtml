! The tree of a formula as MathML Core, which browsers show without help: w3.org/TR/mathml-core. The spaces are those of TeX: a
! browser knows them by its table of operators, and where its place in the formula makes a sign something else, they are written
module mathml_writer
  use html_writing, only: add, add_escaped, html_text
  use tex_alphabets, only: is_slanted_alone, write_letters
  use tex_trees
  implicit none
  private
  public :: write_math

  character(len=*), parameter :: narrow = '<mspace width="0.1667em"></mspace>'

contains

  recursive subroutine write_math(tree, node, out)   ! one element
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    call write_node(tree, node, out, 'o', .false.)
  end subroutine write_math

  ! class: what it is at this place. limits: a sign whose scripts stand above and below
  recursive subroutine write_node(tree, node, out, class, limits)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    character(len=1), intent(in) :: class
    logical, intent(in) :: limits
    associate (n => tree%nodes(node))
      select case (n%kind)
      case (a_row)
        call add(out, '<mrow>')
        call write_children(tree, node, out)
        call add(out, '</mrow>')
      case (a_letter)
        call write_letter(tree, node, out)
      case (a_name)
        call add(out, '<mi>')
        call add_words(out, node_text(tree, node))
        call add(out, '</mi>')
      case (a_number)
        call add(out, '<mn>')
        call add_letters(tree, node, out)
        call add(out, '</mn>')
      case (a_sign)
        call write_sign(tree, node, out, class, limits)
      case (some_words)
        call write_words(tree, node, out)
      case (a_space)
        call write_space(n%how, out)
      case (a_fraction)
        call add(out, '<mfrac')
        if (n%how == 1) call add(out, ' linethickness="0"')
        call add(out, '>')
        call write_all(tree, node, out)
        call add(out, '</mfrac>')
      case (a_script)
        call write_script(tree, node, out, class)
      case (an_accent)
        call write_accent(tree, node, out)
      case (a_grid)
        call write_grid(tree, node, out)
      case default
        call write_frame(tree, node, out)
      end select
    end associate
  end subroutine write_node

  recursive subroutine write_all(tree, node, out)    ! children that each have a place of their own
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    integer :: child
    child = tree%nodes(node)%child
    do while (child > 0)
      call write_node(tree, child, out, 'o', .false.)
      child = tree%nodes(child)%next
    end do
  end subroutine write_all

  recursive subroutine write_children(tree, node, out)           ! side by side
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    integer :: child, behind
    character(len=1) :: before, class, next
    before = ' '
    if (tree%nodes(node)%kind == a_cell .and. tree%nodes(node)%is_tight) before = 'o'
    child = tree%nodes(node)%child
    do while (child > 0)
      class = tree%nodes(child)%class
      behind = next_visible(tree, tree%nodes(child)%next)
      next = ' '
      if (behind > 0) next = tree%nodes(behind)%class
      if (tree%nodes(child)%kind == a_space) then
        call write_node(tree, child, out, 'o', .false.)
        child = tree%nodes(child)%next
        cycle
      end if
      ! An operator without a term at one of its sides is a sign as any other: Appendix G of the TeXbook, rules 5 and 6
      if (class == 'b' .and. (scan(' br(,Sn', before) > 0 .or. scan(' r),', next) > 0)) class = merge('p', 'o', next /= ' ')
      if (class == 'n' .and. scan('o)i', before) > 0) call add(out, narrow)
      call write_node(tree, child, out, class, .false.)
      if (class == 'n' .and. scan('onS', next) > 0) call add(out, narrow)
      before = merge('o', class, class == 'p')
      child = tree%nodes(child)%next
      if (class == 'n' .and. next == 'n') before = 'n'
    end do
  end subroutine write_children

  pure integer function next_visible(tree, node)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    next_visible = node
    do while (next_visible > 0)
      if (tree%nodes(next_visible)%kind /= a_space) return
      next_visible = tree%nodes(next_visible)%next
    end do
  end function next_visible

  subroutine add_letters(tree, node, out)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    character(len=:), allocatable :: text
    integer :: length
    if (tree%nodes(node)%alphabet <= is_plain .and. .not. tree%nodes(node)%is_heavy) then
      call add_escaped(out, node_text(tree, node))
      return
    end if
    allocate (character(len=4*(tree%nodes(node)%last - tree%nodes(node)%first + 1)) :: text)
    call write_letters(tree, node, text, length)
    call add_escaped(out, text(1:length))
  end subroutine add_letters

  subroutine write_letter(tree, node, out)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    call add(out, '<mi')
    associate (n => tree%nodes(node))
      if (n%alphabet /= 0 .and. n%alphabet /= is_slanted .and. .not. n%is_heavy) then
        if (is_slanted_alone(node_text(tree, node))) call add(out, ' mathvariant="normal"')
      end if
    end associate
    call add(out, '>')
    call add_letters(tree, node, out)
    call add(out, '</mi>')
  end subroutine write_letter

  subroutine write_sign(tree, node, out, class, limits)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    character(len=1), intent(in) :: class
    logical, intent(in) :: limits
    character(len=:), allocatable :: sign
    character(len=4) :: size
    logical :: is_bracket
    sign = node_text(tree, node)
    if (tree%nodes(node)%how < 0) then               ! fonts have primes that are raised already
      call add(out, '<mpadded voffset="-0.38em" height="0.4em"><mo scriptlevel="-1" lspace="0" rspace="0">'//sign// &
               '</mo></mpadded>')
      return
    end if
    is_bracket = scan(sign, '()[]{}') == 1 .or. index('⟨⟩⌊⌋⌈⌉', sign) > 0
    call add(out, '<mo')
    associate (n => tree%nodes(node))
      if (n%how == 0 .and. (is_bracket .or. grows(sign))) call add(out, ' stretchy="false"')
      if (n%how >= 1 .and. .not. is_bracket) call add(out, ' stretchy="true"')
      if (n%how > 1) then
        write (size, '(i0, a, i0)') n%how/10, '.', mod(n%how, 10)
        call add(out, ' minsize="'//trim(size)//'em" maxsize="'//trim(size)//'em"')
      end if
      if (is_bracket) then
        if (class == '(' .or. class == ')') call add(out, ' form="'//trim(merge('prefix ', 'postfix', class == '('))//'"')
      else if (class == 'p' .and. scan(sign, '+') + index('−±∓', sign) > 0) then
        call add(out, ' form="prefix"')
      else if (n%is_tight .or. scan('op()i', class) > 0) then
        call add(out, ' lspace="0" rspace="0"')
      else if (class == 'b') then
        call add(out, ' form="infix"')
      else if (sign == ':' .or. class == 'r' .and. n%how > 0) then
        if (class == 'r') call add(out, ' lspace="0.2778em" rspace="0.2778em"')
        if (class /= 'r') call add(out, ' lspace="0.1111em" rspace="0.3333em"')
      end if
    end associate
    if (class == 'S' .and. limits) call add(out, ' movablelimits="false"')
    call add(out, '>')
    call add_escaped(out, sign)
    call add(out, '</mo>')
  end subroutine write_sign

  pure logical function grows(sign)                  ! if nothing forbids it
    character(len=*), intent(in) :: sign
    integer :: code
    grows = sign == '|' .or. sign == '‖'
    if (len(sign) /= 3 .or. grows) return
    code = iand(ichar(sign(1:1)), 15)*4096 + iand(ichar(sign(2:2)), 63)*64 + iand(ichar(sign(3:3)), 63)
    grows = (code >= 8592 .and. code <= 8703) .or. (code >= 10214 .and. code <= 10239) .or. code == 8739 .or. code == 8741
  end function grows

  subroutine write_words(tree, node, out)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    character(len=6), parameter :: classes(4) = ['bold  ', 'italic', 'mono  ', 'sans  ']
    call add(out, '<mtext')
    if (tree%nodes(node)%how > 0) call add(out, ' class="tex-'//trim(classes(tree%nodes(node)%how))//'"')
    call add(out, '>')
    call add_words(out, node_text(tree, node))
    call add(out, '</mtext>')
  end subroutine write_words

  subroutine add_words(out, text)                    ! blanks at the ends would not be shown
    type(html_text), intent(inout) :: out
    character(len=*), intent(in) :: text
    character(len=2), parameter :: hard = achar(194)//achar(160)
    integer :: first, last
    first = 1
    last = len(text)
    if (last == 0) return
    if (text(1:1) == ' ') first = 2
    if (last > first .and. text(last:last) == ' ') last = last - 1
    if (first == 2) call add(out, hard)
    call add_escaped(out, text(first:last))
    if (last < len(text)) call add(out, hard)
  end subroutine add_words

  subroutine write_space(width, out)
    integer, intent(in) :: width       ! in eighteenths of an em
    type(html_text), intent(inout) :: out
    character(len=8) :: text
    write (text, '(f0.4)') width/18.0
    if (text(1:1) == '.') text = '0'//text
    call add(out, '<mspace width="'//trim(text)//'em"></mspace>')
  end subroutine write_space

  recursive subroutine write_script(tree, node, out, class)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    character(len=1), intent(in) :: class
    character(len=10) :: name
    integer :: base, below, above
    logical :: limits
    base = tree%nodes(node)%child
    below = tree%nodes(base)%next
    above = tree%nodes(below)%next
    limits = tree%nodes(node)%how == at_limits
    name = merge('munderover', 'msubsup   ', limits)
    if (tree%nodes(below)%kind == an_end) name = merge('mover', 'msup ', limits)
    if (tree%nodes(above)%kind == an_end) name = merge('munder', 'msub  ', limits)
    call add(out, '<'//trim(name)//'>')
    call write_node(tree, base, out, class, limits)
    if (tree%nodes(below)%kind /= an_end) call write_node(tree, below, out, 'o', .false.)
    if (tree%nodes(above)%kind /= an_end) call write_node(tree, above, out, 'o', .false.)
    call add(out, '</'//trim(name)//'>')
  end subroutine write_script

  recursive subroutine write_accent(tree, node, out)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    integer :: base, mark
    character(len=6) :: name
    character(len=:), allocatable :: sign
    base = tree%nodes(node)%child
    mark = tree%nodes(base)%next
    sign = node_text(tree, mark)
    if (sign == '‾' .or. sign == '_') then           ! few fonts have lines that grow
      call add(out, '<mrow class="tex-'//trim(merge('below', 'above', sign == '_'))//'">')
      call write_node(tree, base, out, 'o', .false.)
      call add(out, '</mrow>')
      return
    end if
    name = merge('munder', 'mover ', tree%nodes(node)%how == 1)
    call add(out, '<'//trim(name)//trim(merge(' accentunder="true"', ' accent="true"     ', tree%nodes(node)%how == 1))//'>')
    call write_node(tree, base, out, 'o', .false.)
    call add(out, '<mo stretchy="'//trim(merge('true ', 'false', tree%nodes(mark)%how == 1))//'">')
    call add_escaped(out, sign)
    call add(out, '</mo></'//trim(name)//'>')
  end subroutine write_accent

  recursive subroutine write_grid(tree, node, out)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    character(len=6), parameter :: classes(0:4) = ['grid  ', 'pairs ', 'cases ', 'middle', 'small ']
    character(len=6), parameter :: sides(3) = ['left  ', 'right ', 'middle']
    integer :: line, cell, side
    associate (n => tree%nodes(node))
      call add(out, '<mtable class="tex-'//trim(classes(n%how))//'"')
      if (n%style == 0) call add(out, ' displaystyle="true"')
      call add(out, '>')
      line = n%child
    end associate
    do while (line > 0)
      call add(out, '<mtr'//trim(merge(' class="tex-ruled"', '                  ', tree%nodes(line)%how == 1))//'>')
      cell = tree%nodes(line)%child
      do while (cell > 0)
        side = tree%nodes(cell)%how
        call add(out, '<mtd')
        if (side > 0) then
          call add(out, ' class="')
          if (mod(side, 4) > 0) call add(out, 'tex-'//trim(sides(mod(side, 4))))
          if (side > 4) call add(out, ' tex-line')
          call add(out, '"')
        end if
        call add(out, '>')
        call write_children(tree, cell, out)
        call add(out, '</mtd>')
        cell = tree%nodes(cell)%next
      end do
      call add(out, '</mtr>')
      line = tree%nodes(line)%next
    end do
    call add(out, '</mtable>')
  end subroutine write_grid

  recursive subroutine write_frame(tree, node, out)  ! roots, sizes, frames and what only takes room
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    type(html_text), intent(inout) :: out
    character(len=:), allocatable :: opening, closing
    associate (n => tree%nodes(node))
      closing = '</mrow>'
      select case (n%kind)
      case (a_root)
        closing = '</msqrt>'
        if (n%child /= n%last_child) closing = '</mroot>'
        opening = '<'//closing(3:)
      case (a_style)
        opening = '<mstyle displaystyle="'//trim(merge('true ', 'false', n%how == 0))//'" scriptlevel="'// &
                  achar(48 + max(0, n%how - 1))//'">'
        closing = '</mstyle>'
      case (hidden)
        closing = '</mphantom></mpadded>'
        if (n%how >= 3) closing = '</mpadded>'
        if (n%how == 0) closing = '</mphantom>'
        opening = '<mphantom>'
        if (n%how == 1 .or. n%how == 4) opening = '<mpadded width="0">'
        if (n%how == 2 .or. n%how == 3) opening = '<mpadded height="0" depth="0">'
        if (n%how == 1 .or. n%how == 2) opening = opening//'<mphantom>'
      case default
        opening = '<mrow class="'//trim(merge('tex-struck', 'tex-frame ', n%how == 1))//'">'
      end select
      call add(out, opening)
      if (n%kind == a_root) call write_all(tree, node, out)
      if (n%kind /= a_root) call write_children(tree, node, out)
      call add(out, closing)
    end associate
  end subroutine write_frame
end module mathml_writer
