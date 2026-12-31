! The commands of TeX and LaTeX in formulas, with their arguments
submodule(tex_reading) tex_commands
  use tex_atoms, only: read_symbol
  implicit none

contains

  recursive module subroutine read_command(r, tex, tree, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer, parameter :: longest_name = 24
    character(len=longest_name) :: name
    integer :: before
    if (r%last - r%first + 1 > longest_name) call refuse(r)
    node = 0
    if (.not. r%is_right) return
    name = tex(r%first:r%last)
    before = r%first
    call read_space(r, tex, tree, trim(name), node)
    if (r%first == before) call read_font(r, tex, tree, trim(name), node)
    if (r%first == before) call read_function(r, tex, tree, trim(name), node)
    if (r%first == before) call read_mark(r, tex, tree, trim(name), node)
    if (r%first == before) call read_construct(r, tex, tree, trim(name), node)
    if (r%first == before) call read_wrapped(r, tex, tree, trim(name), node)
    if (r%first == before .and. r%is_right) call read_symbol(r, tex, tree, node)
  end subroutine read_command

  subroutine read_space(r, tex, tree, name, node)    ! in eighteenths of an em, and commands that show nothing
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex, name
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: width, first, last
    node = 0
    width = 0
    select case (name)
    case (',', 'thinspace')
      width = 3
    case (':', '>', 'medspace')
      width = 4
    case (';', 'thickspace')
      width = 5
    case (' ', 'space', 'nobreakspace', achar(10), achar(9), achar(13))
      width = 5
    case ('enspace', 'enskip')
      width = 9
    case ('quad')
      width = 18
    case ('qquad')
      width = 36
    case ('!', 'negthinspace', 'negmedspace', 'negthickspace', '/', '-', 'nonumber', 'notag', 'relax', 'allowbreak', 'nobreak', &
          'strut', 'mathstrut', 'hfill', 'hfil', 'noindent', 'protect', 'unboldmath', 'ignorespaces', 'displaylimits', 'limits', &
          'nolimits', 'scriptsize', 'footnotesize', 'small', 'normalsize', 'large', 'Large', 'LARGE', 'huge', 'Huge', 'tiny', &
          'hskip', 'kern', 'mkern', 'mskip', 'penalty', 'null', 'centering', 'break', 'par', 'mathsurround', 'bigskip', &
          'medskip', 'smallskip', 'unskip', '*')
      width = 0
    case ('hspace', 'hspace*', 'mspace', 'label', 'color', 'vspace', 'require', 'ref', 'eqref', 'cite')
      call advance(r, tex)
      if (is_token(r, tex, '*')) call advance(r, tex)
      if (is_token(r, tex, '[')) call skip_word(r, tex, first, last)
      call skip_word(r, tex, first, last)
      if (index(name, 'space') > 0) width = width_of(tex(first:last))
      if (index(name, 'ref') > 0 .or. name == 'cite') call refuse(r)
      if (width > 0) call add_space(tree, width, node)
      return
    case default
      return
    end select
    call advance(r, tex)
    if (index(name, 'kern') > 0 .or. index(name, 'skip') > 0 .or. name == 'penalty') call skip_length(r, tex)
    if (width > 0) call add_space(tree, width, node)
  end subroutine read_space

  subroutine add_space(tree, width, node)
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: width
    integer, intent(out) :: node
    call new_node(tree, a_space, node)
    tree%nodes(node)%how = width
  end subroutine add_space

  subroutine skip_length(r, tex)                     ! -1.5pt or 100, without braces
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    character(len=2), parameter :: units(8) = ['pt', 'em', 'ex', 'mu', 'cm', 'mm', 'in', 'pc']
    integer :: at
    if (r%kind /= a_character) return
    at = r%first
    do while (at <= len(tex))
      if (scan(tex(at:at), '-+.0123456789 ') == 0) exit
      at = at + 1
    end do
    if (at == r%first) return
    if (at < len(tex)) then
      if (any(units == tex(at:at + 1))) at = at + 2
    end if
    r%behind = at
    call advance(r, tex)
  end subroutine skip_length

  pure integer function width_of(text)               ! of a length such as 1.5em, at most 10 em
    character(len=*), intent(in) :: text
    real :: value
    integer :: iostat, digits
    width_of = 0
    digits = verify(text//'x', '+-.0123456789') - 1
    if (digits < 1 .or. digits > 8) return
    read (text(1:digits), *, iostat=iostat) value
    if (iostat /= 0) return
    select case (adjustl(text(digits + 1:)))
    case ('em')
      value = 18*value
    case ('ex')
      value = 8*value
    case ('mu')
    case ('cm')
      value = 51*value
    case ('mm')
      value = 5.1*value
    case ('in')
      value = 130*value
    case default
      value = 1.8*value
    end select
    width_of = nint(max(0.0, min(180.0, value)))
  end function width_of

  recursive module subroutine read_font(r, tex, tree, name, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex, name
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: alphabet
    logical :: is_heavy
    node = 0
    alphabet = r%alphabet
    is_heavy = r%is_heavy
    select case (name)
    case ('mathrm', 'mathup', 'mathnormal')
      r%alphabet = merge(0, is_plain, name == 'mathnormal')
    case ('mathbf', 'bold', 'mathbfup')
      r%alphabet = is_bold
    case ('mathit')
      r%alphabet = is_slanted
    case ('mathbb', 'Bbb', 'mathbbm', 'mathds', 'mathbbmss')
      r%alphabet = is_double
    case ('mathcal', 'mathscr', 'EuScript', 'Scr')
      r%alphabet = is_script
    case ('mathfrak', 'frak')
      r%alphabet = is_fraktur
    case ('mathsf', 'mathsfit')
      r%alphabet = is_sans
    case ('mathtt')
      r%alphabet = is_mono
    case ('boldsymbol', 'bm', 'pmb', 'mathbfit')
      r%is_heavy = .true.
    case default
      return
    end select
    call advance(r, tex)
    call read_argument(r, tex, tree, node)
    r%alphabet = alphabet
    r%is_heavy = is_heavy
  end subroutine read_font

  recursive subroutine read_construct(r, tex, tree, name, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex, name
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: first, last
    node = 0
    select case (name)
    case ('frac', 'dfrac', 'tfrac', 'cfrac', 'nicefrac', 'sfrac', 'binom', 'dbinom', 'tbinom')
      call read_fraction(r, tex, tree, name, node)
    case ('ifrac')
      call read_inline_fraction(r, tex, tree, node)
    case ('genfrac')
      call read_general_fraction(r, tex, tree, node)
    case ('sqrt')
      call read_root(r, tex, tree, node)
    case ('left')
      call read_fences(r, tex, tree, node)
    case ('big', 'bigl', 'bigr', 'bigm', 'Big', 'Bigl', 'Bigr', 'Bigm', 'bigg', 'biggl', 'biggr', 'biggm', 'Bigg', 'Biggl', &
          'Biggr', 'Biggm')
      call read_big(r, tex, tree, name, node)
    case ('begin')
      call read_environment(r, tex, tree, node)
    case ('text', 'textrm', 'textnormal', 'textup', 'mbox', 'hbox', 'fbox', 'textsc', 'textmd', 'textbf', 'textit', 'emph', &
          'textsl', 'texttt', 'textsf')
      call advance(r, tex)
      call read_words(r, tex, tree, face_of(name), node)
    case ('tag')
      call read_tag(r, tex, tree, node)
    case ('colorbox', 'fcolorbox', 'raisebox')
      call advance(r, tex)
      call skip_word(r, tex, first, last)
      if (name(1:1) == 'f') call skip_word(r, tex, first, last)
      call read_words(r, tex, tree, 0, node)
    case ('rule')
      call advance(r, tex)
      if (is_token(r, tex, '[')) call skip_word(r, tex, first, last)
      call skip_word(r, tex, first, last)
      if (width_of(tex(first:last)) > 0) call add_space(tree, width_of(tex(first:last)), node)
      call skip_word(r, tex, first, last)
    end select
  end subroutine read_construct

  subroutine read_big(r, tex, tree, name, node)      ! \big to \Bigg with l, r and m at their end
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex, name
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    character(len=1) :: class
    integer :: size
    size = merge(12, 18, name(1:1) == 'b')
    if (index(name, 'igg') > 0) size = size + 12
    class = 'o'
    if (len(name) > 3) then
      if (name(len(name):) == 'l') class = '('
      if (name(len(name):) == 'r') class = ')'
      if (name(len(name):) == 'm') class = 'r'
    end if
    call advance(r, tex)
    call read_fence(r, tex, tree, size, class, node)
  end subroutine read_big

  recursive subroutine read_fraction(r, tex, tree, name, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex, name
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: first, last, style, fraction
    logical :: is_binomial
    is_binomial = index(name, 'binom') > 0
    style = -1
    if (name(1:1) == 'd' .or. name == 'cfrac') style = 0
    if (name(1:1) == 't') style = 1
    call advance(r, tex)
    if (is_token(r, tex, '[')) call skip_word(r, tex, first, last)
    call read_parts(r, tex, tree, style, merge(1, 0, is_binomial), fraction)
    if (is_binomial) call put_fences(tree, fraction, '(', ')', 1)
    call put_style(tree, fraction, style, node)
  end subroutine read_fraction

  recursive subroutine read_inline_fraction(r, tex, tree, node)  ! a/b of the DLMF
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: part
    call advance(r, tex)
    call new_node(tree, a_row, node)
    call read_argument(r, tex, tree, part)
    call append_child(tree, node, part)
    call append_sign(tree, node, '/', 'o', 0)
    call read_argument(r, tex, tree, part)
    call append_child(tree, node, part)
  end subroutine read_inline_fraction

  recursive subroutine read_parts(r, tex, tree, style, how, fraction)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: style, how
    integer, intent(out) :: fraction
    integer :: before, part, i
    before = r%style
    r%style = min(3, merge(style, before, style >= 0) + 1)
    call new_node(tree, a_fraction, fraction)
    tree%nodes(fraction)%how = how
    do i = 1, 2
      call read_argument(r, tex, tree, part)
      call append_child(tree, fraction, part)
    end do
    r%style = before
  end subroutine read_parts

  subroutine put_style(tree, inner, style, node)
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: inner, style
    integer, intent(out) :: node
    node = inner
    if (style < 0) return
    call new_node(tree, a_style, node)
    tree%nodes(node)%how = style
    call append_child(tree, node, inner)
  end subroutine put_style

  subroutine put_fences(tree, node, opening, closing, how)       ! node becomes the row with them
    type(tex_tree), intent(inout) :: tree
    integer, intent(inout) :: node
    character(len=*), intent(in) :: opening, closing
    integer, intent(in) :: how
    integer :: row
    call new_node(tree, a_row, row)
    if (opening /= '') call append_sign(tree, row, opening, '(', how)
    call append_child(tree, row, node)
    if (closing /= '') call append_sign(tree, row, closing, ')', how)
    node = row
  end subroutine put_fences

  recursive subroutine read_general_fraction(r, tex, tree, node) ! {opening}{closing}{width of the line}{style}{above}{below}
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: first(4), last(4), fraction, style, i
    call advance(r, tex)
    do i = 1, 4
      call skip_word(r, tex, first(i), last(i))
    end do
    style = -1
    if (last(4) >= first(4)) style = scan('0123', tex(first(4):first(4))) - 1
    i = 0
    if (last(3) >= first(3)) i = merge(1, 0, verify(tex(first(3):last(3)), '0. ptem') == 0)
    call read_parts(r, tex, tree, style, i, fraction)
    if (r%is_right) call put_fences(tree, fraction, trim(fence_in(tex(first(1):last(1)))), &
      trim(fence_in(tex(first(2):last(2)))), 1)
    call put_style(tree, fraction, style, node)
  end subroutine read_general_fraction

  pure function fence_in(text) result(fence)         ! of the first signs that are one
    character(len=*), intent(in) :: text
    character(len=3) :: fence
    integer :: at
    fence = ''
    at = scan(text, '()[]{}|')
    if (at > 0) fence = text(at:at)
    if (index(text, '\langle') + index(text, '<') > 0) fence = '⟨'
    if (index(text, '\rangle') + index(text, '>') > 0) fence = '⟩'
  end function fence_in

  recursive subroutine read_root(r, tex, tree, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: inner, order, style
    order = 0
    call advance(r, tex)
    if (is_token(r, tex, '[')) then
      call advance(r, tex)
      style = r%style
      r%style = 3
      call read_list(r, tex, tree, order, .true.)
      r%style = style
      if (.not. is_token(r, tex, ']')) call refuse(r)
      call advance(r, tex)
    end if
    call read_argument(r, tex, tree, inner)
    call new_node(tree, a_root, node)
    call append_child(tree, node, inner)
    if (order > 0) call append_child(tree, node, order)
  end subroutine read_root

  recursive subroutine read_tag(r, tex, tree, node)  ! the number of an equation stands beside the formula, or behind its line
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: words
    logical :: has_star
    call advance(r, tex)
    has_star = is_token(r, tex, '*')
    if (has_star) call advance(r, tex)
    call read_words(r, tex, tree, 0, words)
    if (.not. has_star) call put_fences(tree, words, '(', ')', 0)
    node = 0
    if (r%is_in_grid) then
      call new_node(tree, a_row, node)
      call add_space(tree, 36, tree%nodes(node)%child)
      tree%nodes(node)%last_child = tree%nodes(node)%child
      call append_child(tree, node, words)
    else
      if (tree%tag == 0) call new_node(tree, a_row, tree%tag)
      call append_child(tree, tree%tag, words)
    end if
  end subroutine read_tag

  recursive subroutine read_wrapped(r, tex, tree, name, node)    ! commands around formulas that MathML has no word for, or little
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex, name
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: how, first, last, kind
    node = 0
    kind = hidden
    how = 0
    select case (name)
    case ('phantom')
    case ('vphantom')
      how = 1
    case ('hphantom')
      how = 2
    case ('smash')
      how = 3
    case ('mathrlap', 'mathllap', 'mathclap', 'rlap', 'llap')
      how = 4
    case ('boxed')
      kind = a_frame
    case ('cancel', 'bcancel', 'xcancel', 'sout')
      kind = a_frame
      how = 1
    case ('textcolor', 'href', 'bbox', 'class', 'cssId', 'style', 'ensuremath', 'NVar', 'vcenter', &
          'mathsmaller', 'htmlClass', 'htmlId', 'htmlStyle', &
          'htmlData')
      kind = a_row
    case default
      return
    end select
    call advance(r, tex)
    if (is_token(r, tex, '[')) call skip_word(r, tex, first, last)
    if (kind == a_row .and. scan(name, 'NV') == 0 .and. name /= 'ensuremath' .and. name /= 'vcenter' .and. name /= 'bbox' .and. &
        name /= 'mathsmaller') call skip_word(r, tex, first, last)
    call read_argument(r, tex, tree, first)
    if (kind == a_row) then
      node = first
      return
    end if
    call new_node(tree, kind, node)
    tree%nodes(node)%how = how
    call append_child(tree, node, first)
  end subroutine read_wrapped
end submodule tex_commands
