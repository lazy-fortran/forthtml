! What stands above, below or around a formula, and the names of functions
submodule(tex_reading) tex_marks
  use tex_symbols, only: class_of
  implicit none

  character(len=*), parameter :: marks = &           ! names and their signs
    ' hat ˆ widehat ̂ Hat ˆ tilde ˜ widetilde ̃ Tilde ˜ utilde ˜ bar ¯ Bar ¯ vec ⃗ Vec ⃗ dot ˙ Dot ˙ ddot ¨'// &
    ' Ddot ¨ dddot ⃛ ddddot ⃜ check ˇ widecheck ˇ Check ˇ breve ˘ Breve ˘ acute ´ Acute ´ grave ` Grave `'// &
    ' mathring ˚ overline ‾ closure ‾ overlinesegment ‾ underline _ underbar _ underlinesegment _'// &
    ' overbrace ⏞ underbrace ⏟ overbracket ⎴ underbracket ⎵ overparen ⏜ wideparen ⏜ overarc ⏜ overgroup ⏜'// &
    ' underparen ⏝ undergroup ⏝ overrightarrow → underrightarrow → Overrightarrow ⇒ overleftarrow ←'// &
    ' underleftarrow ← overleftrightarrow ↔ underleftrightarrow ↔ overrightharpoon ⇀ overleftharpoon ↼ '
  character(len=*), parameter :: arrows = &
    ' xrightarrow → xleftarrow ← xleftrightarrow ↔ xRightarrow ⇒ xLeftarrow ⇐ xLeftrightarrow ⇔ xmapsto ↦'// &
    ' xhookrightarrow ↪ xhookleftarrow ↩ xrightleftharpoons ⇌ xleftrightharpoons ⇋ xtofrom ⇄ xtwoheadrightarrow ↠'// &
    ' xtwoheadleftarrow ↞ xrightharpoonup ⇀ xleftharpoonup ↼ xrightharpoondown ⇁ xleftharpoondown ↽ xlongequal ═ '
  character(len=*), parameter :: stacked = ' overset underset stackrel overunderset substack not prescript '

contains

  recursive module subroutine read_mark(r, tex, tree, name, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex, name
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    character(len=:), allocatable :: sign
    integer :: inner, how, mark
    logical :: is_below
    node = 0
    call sign_above(name, sign, how, is_below)
    if (sign == '') then
      if (is_below) call read_stacked(r, tex, tree, name, node)
      return
    end if
    call advance(r, tex)
    call read_argument(r, tex, tree, inner)
    call new_node(tree, an_accent, node)
    tree%nodes(node)%how = merge(1, 0, is_below)
    if (index(name, 'brac') > 0 .or. index(name, 'paren') > 0) tree%nodes(node)%limits = 2
    call append_child(tree, node, inner)
    call new_node(tree, a_sign, mark)
    call set_text(tree, mark, sign)
    tree%nodes(mark)%how = how
    call append_child(tree, node, mark)
  end subroutine read_mark

  pure subroutine sign_above(name, sign, how, is_below)          ! how 1: as wide as what it belongs to
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: sign
    integer, intent(out) :: how
    logical, intent(out) :: is_below   ! without a sign: other commands of this kind
    how = 0
    sign = behind_name(marks, name)
    is_below = index(name, 'under') == 1
    if (sign == '') is_below = index(stacked, ' '//name//' ') > 0 .or. behind_name(arrows, name) /= ''
    if (index(name, 'over') == 1 .or. index(name, 'under') == 1 .or. index(name, 'wide') == 1) how = 1
    if (index(name, 'Over') == 1) how = 1
  end subroutine sign_above

  pure integer function place_behind(list, name) result(at)      ! 0: the name is not there
    character(len=*), intent(in) :: list, name
    at = 0
    if (scan(name(1:1), '^_~`''') > 0) return          ! '\_' is no name of the list, but a sign in it
    at = index(list, ' '//name//' ')
    if (at > 0) at = at + len(name) + 2
  end function place_behind

  pure integer function length_behind(list, name) result(length)
    character(len=*), intent(in) :: list, name
    integer :: at
    length = 0
    at = place_behind(list, name)
    if (at > 0) length = index(list(at:), ' ') - 1
  end function length_behind

  pure function behind_name(list, name) result(sign) ! empty: the name is not there
    character(len=*), intent(in) :: list, name
    character(len=length_behind(list, name)) :: sign
    integer :: at
    at = place_behind(list, name)
    if (at > 0) sign = list(at:)
  end function behind_name

  recursive subroutine read_stacked(r, tex, tree, name, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex, name
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: first, second, third, style
    first = 0
    second = 0
    if (name == 'substack') then
      call read_substack(r, tex, tree, node)
      return
    else if (name == 'not') then
      call read_not(r, tex, tree, node)
      return
    end if
    call advance(r, tex)
    style = r%style
    r%style = merge(3, 2, style >= 2)
    if (name(1:1) == 'x') then
      if (is_token(r, tex, '[')) then
        call advance(r, tex)
        call read_list(r, tex, tree, second, .true.)
        if (.not. is_token(r, tex, ']')) call refuse(r)
        call advance(r, tex)
      end if
      call read_argument(r, tex, tree, first)
      r%style = style
      call new_node(tree, a_sign, third)
      call set_text(tree, third, behind_name(arrows, name))
      tree%nodes(third)%how = 1
      tree%nodes(third)%class = 'r'
    else
      call read_argument(r, tex, tree, first)
      if (name == 'underset') second = first
      if (name == 'underset') first = 0
      if (name == 'overunderset' .or. name == 'prescript') call read_argument(r, tex, tree, second)
      r%style = style
      call read_argument(r, tex, tree, third)
      if (name == 'stackrel') tree%nodes(third)%class = 'r'
      if (tree%nodes(third)%kind == a_sign) call take_class(tree, third)
    end if
    call put_scripts(tree, third, second, first, name == 'prescript', node)
  end subroutine read_stacked

  subroutine take_class(tree, node)                  ! a relation with something above stays one
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: node
    character(len=:), allocatable :: sign
    integer :: code
    sign = node_text(tree, node)
    if (len(sign) == 1) then
      if (scan(sign, '=<>:') > 0) tree%nodes(node)%class = 'r'
      if (scan(sign, '+') > 0) tree%nodes(node)%class = 'b'
    else if (len(sign) == 3) then
      code = iand(ichar(sign(1:1)), 15)*4096 + iand(ichar(sign(2:2)), 63)*64 + iand(ichar(sign(3:3)), 63)
      tree%nodes(node)%class = class_of(code)
      if (tree%nodes(node)%class == ' ') tree%nodes(node)%class = 'o'
    end if
    tree%nodes(node)%is_tight = .false.
  end subroutine take_class

  subroutine put_scripts(tree, base, below, above, are_before, node)
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: base
    integer, intent(inout) :: below, above
    logical, intent(in) :: are_before
    integer, intent(out) :: node
    integer :: whole, empty
    if (below == 0) call new_node(tree, an_end, below)
    if (above == 0) call new_node(tree, an_end, above)
    call new_node(tree, a_script, whole)
    tree%nodes(whole)%how = merge(at_side, at_limits, are_before)
    tree%nodes(whole)%class = tree%nodes(base)%class
    if (are_before) call new_node(tree, a_row, empty)
    call append_child(tree, whole, merge(empty, base, are_before))
    call append_child(tree, whole, below)
    call append_child(tree, whole, above)
    node = whole
    if (.not. are_before) return
    call new_node(tree, a_row, node)
    call append_child(tree, node, whole)
    call append_child(tree, node, base)
  end subroutine put_scripts

  recursive subroutine read_not(r, tex, tree, node)  ! \not=, a sign of its own where Unicode has one
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    character(len=*), parameter :: plain = '∈∋≡⊂⊃⊆⊇∼≈≅≤≥∣∥∃→≃≺≻'
    character(len=*), parameter :: crossed = '∉∌≢⊄⊅⊈⊉≁≉≇≰≱∤∦∄↛≄⊀⊁'
    character(len=:), allocatable :: sign
    integer :: at
    call advance(r, tex)
    call read_argument(r, tex, tree, node)
    if (tree%nodes(node)%kind /= a_sign .and. tree%nodes(node)%kind /= a_letter) call refuse(r)
    if (.not. r%is_right) return
    sign = node_text(tree, node)
    at = 0
    if (len(sign) == 3) at = index(plain, sign)
    if (at > 0) then
      sign = crossed(at:at + 2)
    else if (len(sign) == 1 .and. scan(sign, '=<>') > 0) then
      at = index('=<>', sign)
      sign = '≠≮≯'
      sign = sign(3*at - 2:3*at)
    else
      sign = sign//'̸'
    end if
    call set_text(tree, node, sign)
    tree%nodes(node)%kind = a_sign
    tree%nodes(node)%class = 'r'
    tree%nodes(node)%is_tight = r%style >= 2
  end subroutine read_not

  recursive subroutine read_substack(r, tex, tree, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    call advance(r, tex)
    if (.not. is_token(r, tex, '{')) call refuse(r)
    call advance(r, tex)
    call new_node(tree, a_grid, node)
    tree%nodes(node)%how = grid_small
    call read_lines(r, tex, tree, node, [integer ::], .false.)
    if (.not. is_token(r, tex, '}')) call refuse(r)
    call advance(r, tex)
  end subroutine read_substack

  recursive module subroutine read_function(r, tex, tree, name, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex, name
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    character(len=:), allocatable :: words
    integer :: limits
    node = 0
    limits = 0
    words = name
    select case (name)
    case ('lim', 'max', 'min', 'sup', 'inf', 'det', 'gcd', 'Pr', 'plim')
      limits = 1
    case ('argmax', 'argmin', 'limsup', 'liminf', 'injlim', 'projlim', 'varliminf', 'varlimsup', 'varinjlim', 'varprojlim')
      limits = 1
      if (words(1:3) == 'var') words = words(4:)
      words = words(1:len(words) - 3)//' '//words(len(words) - 2:)   ! a narrow space
    case ('sin', 'cos', 'tan', 'cot', 'sec', 'csc', 'sinh', 'cosh', 'tanh', 'coth', 'sech', 'csch', 'arcsin', 'arccos', &
          'arctan', 'arccot', 'arcsec', 'arccsc', 'arsinh', 'arcosh', 'artanh', 'arcoth', 'arg', 'deg', 'dim', 'exp', 'hom', &
          'ker', 'lg', 'ln', 'log', 'sgn', 'cosec', 'arcctg', 'arctg', 'ch', 'cth', 'ctg', 'cotg', 'sh', 'tg', 'th')
      limits = 0
    case ('mathop', 'mathrel', 'mathbin', 'mathord', 'mathopen', 'mathclose', 'mathpunct', 'mathinner', 'operatorname', &
          'operatornamewithlimits', 'bmod', 'mod', 'pmod', 'pod', 'bra', 'ket', 'braket', 'Bra', 'Ket', 'Braket', 'set', &
          'Set')
      call read_classed(r, tex, tree, name, node)
      return
    case default
      return
    end select
    call advance(r, tex)
    call new_node(tree, a_name, node)
    call set_text(tree, node, words)
    tree%nodes(node)%class = 'n'
    tree%nodes(node)%limits = limits
  end subroutine read_function

  recursive subroutine read_classed(r, tex, tree, name, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex, name
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: alphabet
    logical :: has_limits
    call advance(r, tex)
    has_limits = is_token(r, tex, '*') .and. name == 'operatorname'
    if (has_limits) call advance(r, tex)
    alphabet = r%alphabet
    if (index(name, 'operatorname') == 1) r%alphabet = is_plain
    if (index(name, 'mod') + index(name, 'pod') > 0) then
      call read_modulus(r, tex, tree, name, node)
      return
    end if
    call read_argument(r, tex, tree, node)
    r%alphabet = alphabet
    associate (n => tree%nodes(node))
      n%is_tight = r%style >= 2
      select case (name)
      case ('mathrel')
        n%class = 'r'
      case ('mathbin')
        n%class = 'b'
      case ('mathopen')
        n%class = '('
      case ('mathclose')
        n%class = ')'
      case ('mathpunct')
        n%class = ','
      case ('mathop', 'operatorname', 'operatornamewithlimits')
        n%class = 'n'
        if (n%kind == a_sign) n%class = 'S'
        n%limits = merge(0, 1, name == 'operatorname' .and. .not. has_limits)
      end select
    end associate
    select case (name)
    case ('bra', 'Bra')
      call put_around(tree, node, '⟨', '|')
    case ('ket', 'Ket')
      call put_around(tree, node, '|', '⟩')
    case ('braket', 'Braket')
      call put_around(tree, node, '⟨', '⟩')
    case ('set', 'Set')
      call put_around(tree, node, '{', '}')
    end select
  end subroutine read_classed

  subroutine put_around(tree, node, opening, closing)
    type(tex_tree), intent(inout) :: tree
    integer, intent(inout) :: node
    character(len=*), intent(in) :: opening, closing
    integer :: row
    call new_node(tree, a_row, row)
    call append_sign(tree, row, opening, '(', 0)
    call append_child(tree, row, node)
    call append_sign(tree, row, closing, ')', 0)
    node = row
  end subroutine put_around

  recursive subroutine read_modulus(r, tex, tree, name, node)    ! a mod b, a (mod b), a (b)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex, name
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: word, inner
    call new_node(tree, a_row, node)
    call append_space(merge(4, 8, name == 'bmod'))
    if (name(1:1) == 'p') call append_sign(tree, node, '(', '(', 0)
    if (name /= 'pod') then
      call new_node(tree, a_name, word)
      call set_text(tree, word, 'mod')
      call append_child(tree, node, word)
      call append_space(merge(4, 6, name == 'bmod'))
    end if
    if (name == 'bmod') return
    call read_argument(r, tex, tree, inner)
    call append_child(tree, node, inner)
    if (name(1:1) == 'p') call append_sign(tree, node, ')', ')', 0)

  contains

    subroutine append_space(width)
      integer, intent(in) :: width
      integer :: space
      call new_node(tree, a_space, space)
      tree%nodes(space)%how = width
      call append_child(tree, node, space)
    end subroutine append_space
  end subroutine read_modulus
end submodule tex_marks
