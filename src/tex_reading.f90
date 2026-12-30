! From the text of a formula in TeX to its tree. A list of signs ends at everything that it does not know as its own part, and who
! began the list looks whether this is the end that belongs to it. A formula with an error or an unknown command is refused as a
! whole, never read halfway
module tex_reading
  use tex_atoms, only: read_sign, append_sign
  use tex_tokens
  use tex_trees
  implicit none
  private
  public :: read_formula, longest_formula

  integer, parameter :: longest_formula = 20000      ! bytes
  integer, parameter :: deepest = 48                 ! browsers read 512 elements in each other

  interface
    ! node 0: a command that shows nothing. The current token is the command, and afterwards the one behind it
    recursive module subroutine read_command(r, tex, tree, node)
      type(tex_reader), intent(inout) :: r
      character(len=*), intent(in) :: tex
      type(tex_tree), intent(inout) :: tree
      integer, intent(out) :: node
    end subroutine read_command

    recursive module subroutine read_font(r, tex, tree, name, node)       ! \mathbf{...}. 0: name is none of these
      type(tex_reader), intent(inout) :: r
      character(len=*), intent(in) :: tex, name
      type(tex_tree), intent(inout) :: tree
      integer, intent(out) :: node
    end subroutine read_font

    recursive module subroutine read_mark(r, tex, tree, name, node)       ! \hat{...} and all that stands above or below
      type(tex_reader), intent(inout) :: r
      character(len=*), intent(in) :: tex, name
      type(tex_tree), intent(inout) :: tree
      integer, intent(out) :: node
    end subroutine read_mark

    recursive module subroutine read_function(r, tex, tree, name, node)   ! \sin, \lim, \operatorname{...}
      type(tex_reader), intent(inout) :: r
      character(len=*), intent(in) :: tex, name
      type(tex_tree), intent(inout) :: tree
      integer, intent(out) :: node
    end subroutine read_function

    recursive module subroutine read_fences(r, tex, tree, node)           ! from \left to \right
      type(tex_reader), intent(inout) :: r
      character(len=*), intent(in) :: tex
      type(tex_tree), intent(inout) :: tree
      integer, intent(out) :: node
    end subroutine read_fences

    module subroutine read_fence(r, tex, tree, how, class, node)          ! one of them
      type(tex_reader), intent(inout) :: r
      character(len=*), intent(in) :: tex
      type(tex_tree), intent(inout) :: tree
      integer, intent(in) :: how
      character(len=1), intent(in) :: class
      integer, intent(out) :: node
    end subroutine read_fence

    recursive module subroutine read_environment(r, tex, tree, node)      ! from \begin to \end
      type(tex_reader), intent(inout) :: r
      character(len=*), intent(in) :: tex
      type(tex_tree), intent(inout) :: tree
      integer, intent(out) :: node
    end subroutine read_environment

    recursive module subroutine read_lines(r, tex, tree, grid, columns, starts_right)
      type(tex_reader), intent(inout) :: r
      character(len=*), intent(in) :: tex
      type(tex_tree), intent(inout) :: tree
      integer, intent(in) :: grid, columns(:)
      logical, intent(in) :: starts_right
    end subroutine read_lines

    recursive module subroutine read_words(r, tex, tree, how, node)       ! \text{...}. how: see some_words in mathml_writer
      type(tex_reader), intent(inout) :: r
      character(len=*), intent(in) :: tex
      type(tex_tree), intent(inout) :: tree
      integer, intent(in) :: how
      integer, intent(out) :: node
    end subroutine read_words
  end interface

contains

  subroutine read_formula(tex, is_display, tree, is_right)
    character(len=*), intent(in) :: tex
    logical, intent(in) :: is_display
    type(tex_tree), intent(inout) :: tree
    logical, intent(out) :: is_right
    type(tex_reader) :: r
    integer :: grid, line
    call clear_formula(tree)
    is_right = .false.
    if (len(tex) > longest_formula) return
    if (.not. is_utf8(tex)) return
    call start_reading(r, tex, merge(0, 1, is_display))
    call new_node(tree, a_grid, grid)
    call read_lines(r, tex, tree, grid, [integer ::], .false.)
    if (r%kind /= at_end) call refuse(r)
    is_right = r%is_right
    if (.not. is_right) return
    tree%root = grid
    line = tree%nodes(grid)%child
    if (child_count(tree, grid) == 2) then
      tree%nodes(grid)%how = merge(grid_pairs, grid_middle, child_count(tree, line) == 2)
    else if (line == 0) then
      is_right = .false.
    else if (child_count(tree, line) == 2) then
      tree%nodes(grid)%how = grid_pairs
    else
      tree%root = tree%nodes(line)%child
      tree%nodes(tree%root)%kind = a_row
    end if
  end subroutine read_formula

  subroutine enter(r)
    type(tex_reader), intent(inout) :: r
    r%depth = r%depth + 1
    if (r%depth > deepest) call refuse(r)
  end subroutine enter

  ! Up to the end of the group, the cell or the fences. in_brackets: also ] ends it
  recursive subroutine read_list(r, tex, tree, row, in_brackets)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: row
    logical, intent(in), optional :: in_brackets
    type(tex_reader) :: before
    integer :: node, goal
    logical :: is_done
    before = r
    call enter(r)
    call new_node(tree, a_row, row)
    goal = row
    do while (.not. ends_list(r, tex, in_brackets))
      is_done = .false.
      if (r%kind == a_command) call read_switch(r, tex, tree, row, goal, is_done)
      if (is_done) cycle
      call read_item(r, tex, tree, node)
      if (node > 0) call append_item(tree, goal, node)
    end do
    r%depth = before%depth
    r%alphabet = before%alphabet
    r%is_heavy = before%is_heavy
    r%style = before%style
  end subroutine read_list

  pure logical function ends_list(r, tex, in_brackets)
    type(tex_reader), intent(in) :: r
    character(len=*), intent(in) :: tex
    logical, intent(in), optional :: in_brackets
    ends_list = r%kind == at_end
    if (ends_list) return
    select case (token(r, tex))
    case ('}', '&', '$', '\\', '\cr', '\right', '\middle', '\end', '\newline', '\)', '\]')
      ends_list = .true.
    case (']')
      if (present(in_brackets)) ends_list = in_brackets
    end select
  end function ends_list

  ! Commands that change all that follows in the group, or take what stands before them
  recursive subroutine read_switch(r, tex, tree, row, goal, is_done)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: row
    integer, intent(inout) :: goal
    logical, intent(out) :: is_done
    integer :: style
    is_done = .true.
    style = -1
    select case (token(r, tex))
    case ('\displaystyle')
      style = 0
    case ('\textstyle')
      style = 1
    case ('\scriptstyle')
      style = 2
    case ('\scriptscriptstyle')
      style = 3
    case ('\rm', '\normalfont')
      r%alphabet = is_plain
    case ('\bf', '\bfseries')
      r%alphabet = is_bold
    case ('\it', '\mit')
      r%alphabet = is_slanted
    case ('\cal')
      r%alphabet = is_script
    case ('\sf')
      r%alphabet = is_sans
    case ('\tt')
      r%alphabet = is_mono
    case ('\boldmath')
      r%is_heavy = .true.
    case ('\over', '\atop', '\choose', '\brace', '\brack')
      call read_divided(r, tex, tree, row)
      return
    case default
      is_done = .false.
      return
    end select
    call advance(r, tex)
    if (style >= 0) call open_style(r, tree, goal, style)
  end subroutine read_switch

  subroutine open_style(r, tree, goal, style)
    type(tex_reader), intent(inout) :: r
    type(tex_tree), intent(inout) :: tree
    integer, intent(inout) :: goal
    integer, intent(in) :: style
    integer :: node
    call enter(r)
    r%style = style
    call new_node(tree, a_style, node)
    tree%nodes(node)%how = style
    call append_child(tree, goal, node)
    goal = node
  end subroutine open_style

  recursive subroutine read_divided(r, tex, tree, row)           ! a \over b: all of the group before and behind
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: row
    character(len=2) :: fences
    integer :: above, below, fraction
    logical :: has_line
    has_line = is_token(r, tex, '\over')
    fences = ''
    if (is_token(r, tex, '\choose')) fences = '()'
    if (is_token(r, tex, '\brace')) fences = '{}'
    if (is_token(r, tex, '\brack')) fences = '[]'
    call advance(r, tex)
    call new_node(tree, a_row, above)
    tree%nodes(above)%child = tree%nodes(row)%child
    tree%nodes(above)%last_child = tree%nodes(row)%last_child
    tree%nodes(row)%child = 0
    tree%nodes(row)%last_child = 0
    call read_list(r, tex, tree, below)
    call new_node(tree, a_fraction, fraction)
    tree%nodes(fraction)%how = merge(0, 1, has_line)
    call append_child(tree, fraction, above)
    call append_child(tree, fraction, below)
    if (fences /= '') call append_sign(tree, row, fences(1:1), '(', 1)
    call append_child(tree, row, fraction)
    if (fences /= '') call append_sign(tree, row, fences(2:2), ')', 1)
  end subroutine read_divided

  subroutine append_item(tree, row, node)            ! letters of another alphabet than the usual one are one word
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: row, node
    integer :: last
    last = tree%nodes(row)%last_child
    if (last > 0) then
      if (tree%nodes(last)%kind == a_sign .and. tree%nodes(node)%kind == a_sign .and. tree%nodes(last)%how == 0) then
        if (node_text(tree, last) == ':' .and. node_text(tree, node) == '=') then
          tree%nodes(last)%last = tree%nodes(node)%last        ! := is one sign
          return
        end if
      end if
      associate (a => tree%nodes(last), b => tree%nodes(node))
        if (a%kind == a_letter .and. b%kind == a_letter .and. a%alphabet > 0 .and. a%alphabet == b%alphabet .and. &
            (a%is_heavy .eqv. b%is_heavy)) then
          if (a%last + 1 == b%first .and. b%first == b%last .and. iachar(tree%text(a%first:a%first)) < 128) then
            a%last = b%last
            return
          end if
        end if
      end associate
    end if
    call append_child(tree, row, node)
  end subroutine append_item

  recursive subroutine read_item(r, tex, tree, node)             ! with its scripts
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    if (begins_script(r, tex)) then
      call new_node(tree, a_row, node)
    else
      call read_atom(r, tex, tree, node, .false.)
    end if
    if (node == 0) return
    do while (begins_script(r, tex))
      call read_scripts(r, tex, tree, node)
    end do
  end subroutine read_item

  pure logical function begins_script(r, tex)
    type(tex_reader), intent(in) :: r
    character(len=*), intent(in) :: tex
    begins_script = .false.
    if (r%kind == at_end) return
    select case (token(r, tex))
    case ('^', '_', '''', '\limits', '\nolimits', '\displaylimits', '\sp', '\sb')
      begins_script = .true.
    end select
  end function begins_script

  recursive subroutine read_scripts(r, tex, tree, node)          ! one of each kind. node becomes the whole
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(inout) :: node
    integer :: above, below, primes, limits, whole
    above = 0
    below = 0
    primes = 0
    limits = tree%nodes(node)%limits
    do while (begins_script(r, tex))
      select case (token(r, tex))
      case ('^', '\sp')
        if (above > 0) exit
        call read_script(r, tex, tree, above)
      case ('_', '\sb')
        if (below > 0) exit
        call read_script(r, tex, tree, below)
      case ('''')
        primes = primes + 1
        call advance(r, tex)
      case default
        if (is_token(r, tex, '\limits')) limits = 2
        if (is_token(r, tex, '\nolimits')) limits = 0
        call advance(r, tex)
      end select
    end do
    if (primes > 0) call add_primes(tree, primes, above)
    if (above == 0 .and. below == 0) then
      tree%nodes(node)%limits = limits
      return
    end if
    if (above == 0) call new_node(tree, an_end, above)
    if (below == 0) call new_node(tree, an_end, below)
    call new_node(tree, a_script, whole)
    tree%nodes(whole)%how = merge(at_limits, at_side, limits == 2 .or. (limits == 1 .and. r%style == 0))
    tree%nodes(whole)%class = tree%nodes(node)%class
    call append_child(tree, whole, node)
    call append_child(tree, whole, below)
    call append_child(tree, whole, above)
    node = whole
  end subroutine read_scripts

  recursive subroutine read_script(r, tex, tree, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: style
    call advance(r, tex)
    style = r%style
    r%style = merge(3, 2, style >= 2)
    call read_argument(r, tex, tree, node)
    r%style = style
  end subroutine read_script

  subroutine add_primes(tree, primes, above)         ! before what stands above already
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: primes
    integer, intent(inout) :: above
    character(len=*), parameter :: signs = '′″‴⁗'
    integer :: node, row
    call new_node(tree, a_sign, node)
    if (primes <= 4) call set_text(tree, node, signs(3*primes - 2:3*primes))
    if (primes > 4) call set_text(tree, node, repeat(signs(1:3), primes))
    tree%nodes(node)%how = -1
    if (above > 0) then
      call new_node(tree, a_row, row)
      call append_child(tree, row, node)
      call append_child(tree, row, above)
      node = row
    end if
    above = node
  end subroutine add_primes

  ! What stands behind a command or ^: a group, or a single sign, also only one digit
  recursive subroutine read_argument(r, tex, tree, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    call enter(r)
    node = 0
    if (ends_list(r, tex)) call refuse(r)
    if (r%is_right) then
      call read_atom(r, tex, tree, node, .true.)
    end if
    if (node == 0) call new_node(tree, a_row, node)
    r%depth = r%depth - 1
  end subroutine read_argument

  recursive subroutine read_atom(r, tex, tree, node, is_single)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    logical, intent(in) :: is_single
    node = 0
    if (r%kind == a_command) then
      call read_command(r, tex, tree, node)
    else if (is_token(r, tex, '{')) then
      call read_group(r, tex, tree, node)
    else
      call read_sign(r, tex, tree, node, is_single)
    end if
  end subroutine read_atom

  recursive subroutine read_group(r, tex, tree, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    call advance(r, tex)
    call read_list(r, tex, tree, node)
    if (.not. is_token(r, tex, '}')) call refuse(r)
    call advance(r, tex)
    if (child_count(tree, node) /= 1) return
    if (tree%nodes(tree%nodes(node)%child)%kind == a_style) return
    node = tree%nodes(node)%child                    ! braces around one thing make it an ordinary sign
    tree%nodes(node)%class = 'o'
    tree%nodes(node)%is_tight = .true.
    tree%nodes(node)%limits = 0
  end subroutine read_group
end module tex_reading
