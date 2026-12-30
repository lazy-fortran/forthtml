! Matrices, cases, lines that stand below each other
submodule(tex_reading) tex_grids
  implicit none

  integer, parameter :: most_columns = 64

contains

  recursive module subroutine read_environment(r, tex, tree, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    type(tex_reader) :: before
    character(len=:), allocatable :: name
    integer :: first, last, end_first, end_last, columns(most_columns), count
    character(len=3) :: fences(2)
    node = 0
    before = r
    call enter(r)
    call advance(r, tex)
    call skip_word(r, tex, first, last)
    name = tex(first:last)
    if (name(max(1, len(name)):) == '*') name = name(1:len(name) - 1)
    count = 0
    if (is_token(r, tex, '[') .and. (index(name, 'ed') > 0 .or. index(name, 'array') > 0 .or. index(name, 'matrix') > 0)) &
      call skip_word(r, tex, first, end_last)
    if (scan(name, 't') > 0 .and. index(name, 'alignat') + index(name, 'alignedat') > 0) call skip_word(r, tex, first, end_last)
    if (index(name, 'array') > 0) then
      call skip_word(r, tex, first, end_last)
      if (r%is_right) call read_columns(tex(first:end_last), columns, count)
      if (count < 0) call refuse(r)
    end if
    first = last - len(name) + 1
    fences = ''
    select case (name)
    case ('equation', 'math', 'displaymath', 'subequations')
      call read_list(r, tex, tree, node)
    case default
      call read_grid(r, tex, tree, name, columns(1:max(0, count)), fences, node)
    end select
    if (.not. is_token(r, tex, '\end')) call refuse(r)
    call advance(r, tex)
    call skip_word(r, tex, end_first, end_last)
    if (r%is_right) then
      if (trim_star(tex(end_first:end_last)) /= name) call refuse(r)
    end if
    r%depth = before%depth
    r%style = before%style
    r%is_in_grid = before%is_in_grid
  end subroutine read_environment

  pure function trim_star(name) result(short)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: short
    short = name
    if (len(name) == 0) return
    if (name(len(name):) == '*') short = name(1:len(name) - 1)
  end function trim_star

  recursive subroutine read_grid(r, tex, tree, name, columns, fences, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex, name
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: columns(:)
    character(len=3), intent(inout) :: fences(2)
    integer, intent(out) :: node
    integer :: grid, row, how
    r%style = max(1, r%style)
    how = grid_plain
    select case (name)
    case ('matrix', 'array', 'subarray')
    case ('pmatrix', 'bmatrix', 'Bmatrix', 'vmatrix', 'Vmatrix')
      fences = fences_of(name(1:1))
    case ('smallmatrix')
      how = grid_small
    case ('psmallmatrix', 'bsmallmatrix', 'Bsmallmatrix', 'vsmallmatrix', 'Vsmallmatrix')
      how = grid_small
      fences = fences_of(name(1:1))
    case ('cases', 'dcases', 'rcases', 'drcases')
      how = grid_cases
      if (index(name, 'rcases') == 0) fences(1) = '{'
      if (index(name, 'rcases') > 0) fences(2) = '}'
      if (name(1:1) == 'd') r%style = 0
    case ('aligned', 'align', 'split', 'alignat', 'alignedat', 'flalign', 'eqnarray', 'darray', 'gather', 'gathered', &
          'multline', 'multlined')
      r%style = 0
      how = grid_pairs
      if (name == 'eqnarray' .or. name == 'darray') how = grid_plain
      if (name(1:1) == 'g' .or. name(1:1) == 'm') how = grid_middle
    case default
      call refuse(r)
    end select
    if (how == grid_small) r%style = 2
    call new_node(tree, a_grid, grid)
    tree%nodes(grid)%how = how
    tree%nodes(grid)%style = r%style
    r%is_in_grid = .true.
    if (name == 'eqnarray') call read_lines(r, tex, tree, grid, [2, 3, 1], .true.)
    if (name /= 'eqnarray') call read_lines(r, tex, tree, grid, columns, how == grid_pairs)
    node = grid
    if (all(fences == '')) return
    call new_node(tree, a_row, row)
    if (fences(1) /= '') call append_sign(tree, row, trim(fences(1)), '(', 1)
    call append_child(tree, row, grid)
    if (fences(2) /= '') call append_sign(tree, row, trim(fences(2)), ')', 1)
    node = row
  end subroutine read_grid

  pure function fences_of(sign) result(fences)
    character(len=1), intent(in) :: sign
    character(len=3) :: fences(2)
    select case (sign)
    case ('p')
      fences = [character(len=3) :: '(', ')']
    case ('b')
      fences = [character(len=3) :: '[', ']']
    case ('B')
      fences = [character(len=3) :: '{', '}']
    case ('v')
      fences = [character(len=3) :: '|', '|']
    case default
      fences = [character(len=3) :: '‖', '‖']
    end select
  end function fences_of

  pure subroutine read_columns(text, columns, count) ! such as l|c@{ }r. count -1: something else
    character(len=*), intent(in) :: text
    integer, intent(out) :: columns(:), count
    integer :: i, depth, line
    count = 0
    columns = 0
    line = 0
    i = 1
    do while (i <= len(text))
      if (count == size(columns)) count = -1
      if (count < 0) return
      select case (text(i:i))
      case ('l', 'r', 'c')
        count = count + 1
        columns(count) = index('lrc', text(i:i)) + line
        line = 0
      case ('|')
        line = 4
      case (' ', achar(10))
      case ('@', '!', '>', '<')
        depth = 0
        do i = i + 1, len(text)
          if (text(i:i) == '{') depth = depth + 1
          if (text(i:i) == '}') depth = depth - 1
          if (depth <= 0) exit
        end do
      case default
        count = -1
      end select
      i = i + 1
    end do
  end subroutine read_columns

  ! Lines of cells up to what is neither & nor \\. starts_right: a sign at the start of every second cell stands between two terms
  recursive module subroutine read_lines(r, tex, tree, grid, columns, starts_right)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: grid, columns(:)
    logical, intent(in) :: starts_right
    integer :: line, cell, column, rule, first, last
    do
      call new_node(tree, a_line, line)
      call skip_rules(r, tex, rule)
      tree%nodes(line)%how = rule
      column = 0
      do
        column = column + 1
        call read_list(r, tex, tree, cell)
        tree%nodes(cell)%kind = a_cell
        if (column <= size(columns)) tree%nodes(cell)%how = columns(column)
        tree%nodes(cell)%is_tight = starts_right .and. mod(column, 2) == 0
        call append_child(tree, line, cell)
        if (.not. is_token(r, tex, '&')) exit
        call advance(r, tex)
      end do
      if (column > 1 .or. tree%nodes(cell)%child > 0) then
        call append_child(tree, grid, line)
      else if (is_line_end(r, tex) .and. tree%nodes(grid)%child > 0) then
        call append_child(tree, grid, line)
      end if
      if (.not. is_line_end(r, tex)) return
      call advance(r, tex)
      if (is_token(r, tex, '*')) call advance(r, tex)
      if (is_token(r, tex, '[')) then
        if (is_length(tex(r%last + 1:min(len(tex), r%last + 20)))) call skip_word(r, tex, first, last)
      end if
    end do
  end subroutine read_lines

  pure logical function is_line_end(r, tex)
    type(tex_reader), intent(in) :: r
    character(len=*), intent(in) :: tex
    is_line_end = is_token(r, tex, '\\') .or. is_token(r, tex, '\cr') .or. is_token(r, tex, '\newline')
  end function is_line_end

  pure logical function is_length(text)              ! 2pt] and not the beginning of [a, b]
    character(len=*), intent(in) :: text
    integer :: at
    at = index(text, ']') - 1
    is_length = at > 1
    if (is_length) is_length = verify(text(1:at), '+-.0123456789 ptemxucin\') == 0 .and. scan(text(1:1), '-.0123456789') > 0
  end function is_length

  subroutine skip_rules(r, tex, rule)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    integer, intent(out) :: rule       ! 1: there was a line
    integer :: first, last
    rule = 0
    do
      if (is_token(r, tex, '\hline') .or. is_token(r, tex, '\hdashline') .or. is_token(r, tex, '\toprule') .or. &
          is_token(r, tex, '\midrule') .or. is_token(r, tex, '\bottomrule')) then
        call advance(r, tex)
      else if (is_token(r, tex, '\cline')) then
        call advance(r, tex)
        call skip_word(r, tex, first, last)
      else
        return
      end if
      rule = 1
    end do
  end subroutine skip_rules
end submodule tex_grids
