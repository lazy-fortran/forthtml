! Fences that grow with what stands between them, and words
submodule(tex_reading) tex_fences
  use tex_atoms, only: read_sign, read_symbol
  implicit none

contains

  recursive module subroutine read_fences(r, tex, tree, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: fence, inner
    call enter(r)
    call new_node(tree, a_row, node)
    tree%nodes(node)%class = 'i'
    call advance(r, tex)
    call read_fence(r, tex, tree, 1, '(', fence)
    if (fence > 0) call append_child(tree, node, fence)
    do
      call read_list(r, tex, tree, inner)
      call append_child(tree, node, inner)
      if (.not. is_token(r, tex, '\middle')) exit
      call advance(r, tex)
      call read_fence(r, tex, tree, 1, 'r', fence)
      if (fence > 0) call append_child(tree, node, fence)
    end do
    if (.not. is_token(r, tex, '\right')) call refuse(r)
    call advance(r, tex)
    call read_fence(r, tex, tree, 1, ')', fence)
    if (fence > 0) call append_child(tree, node, fence)
    r%depth = r%depth - 1
    if (r%is_right .and. is_flat(tree, node)) call keep_small(tree, node)
  end subroutine read_fences

  ! Nothing in the row is higher than a letter with scripts. TeX takes the usual fences then, browsers would take larger ones
  pure recursive logical function is_flat(tree, node) result(flat)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    integer :: child
    child = tree%nodes(node)%child
    flat = .true.
    do while (child > 0 .and. flat)
      select case (tree%nodes(child)%kind)
      case (a_letter, a_number, a_name, some_words, a_space, an_end)
      case (a_sign)
        flat = tree%nodes(child)%class /= 'S' .and. tree%nodes(child)%how <= 1
      case (a_row, an_accent)
        flat = is_flat(tree, child)
      case (a_script)
        flat = tree%nodes(child)%how == at_side
        if (flat) flat = is_flat(tree, child)
      case default
        flat = .false.
      end select
      child = tree%nodes(child)%next
    end do
  end function is_flat

  subroutine keep_small(tree, node)
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: node
    integer :: child
    child = tree%nodes(node)%child
    do while (child > 0)
      if (tree%nodes(child)%kind == a_sign) tree%nodes(child)%how = 0
      child = tree%nodes(child)%next
    end do
  end subroutine keep_small

  module subroutine read_fence(r, tex, tree, how, class, node)   ! node 0: a point, which stands for none
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: how
    character(len=1), intent(in) :: class
    integer, intent(out) :: node
    integer :: style
    node = 0
    if (is_token(r, tex, '.')) then
      call advance(r, tex)
      return
    end if
    style = r%style
    r%style = 0
    if (r%kind == a_command) call read_symbol(r, tex, tree, node)
    if (r%kind == a_character .and. node == 0) then
      if (scan(tex(r%first:r%first), '()[]|/<>') > 0 .or. r%last > r%first) then
        call read_sign(r, tex, tree, node, .true.)
      else
        call refuse(r)
      end if
    end if
    r%style = style
    if (node == 0) call refuse(r)
    if (.not. r%is_right) return
    tree%nodes(node)%kind = a_sign
    tree%nodes(node)%how = how
    tree%nodes(node)%class = class
    tree%nodes(node)%is_tight = class /= 'r'
    if (node_text(tree, node) == '<') call set_text(tree, node, '⟨')
    if (node_text(tree, node) == '>') call set_text(tree, node, '⟩')
  end subroutine read_fence

  ! At the braces of the words. Formulas between dollar signs may stand in them, and other commands for words
  recursive module subroutine read_words(r, tex, tree, how, node)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: how
    integer, intent(out) :: node
    integer :: at, words, first
    call enter(r)
    call new_node(tree, a_row, node)
    if (.not. is_token(r, tex, '{')) then            ! a single sign
      if (r%kind /= a_character .or. ends_list(r, tex)) call refuse(r)
      if (r%is_right) call open_words(tex(r%first:r%last))
      call advance(r, tex)
      r%depth = r%depth - 1
      return
    end if
    at = r%last + 1
    words = 0
    do while (r%is_right)
      if (at > len(tex)) then
        call refuse(r)
      else if (tex(at:at) == '}') then
        exit
      else if (tex(at:at) == '$') then
        call read_inner_formula(r, tex, tree, node, at)
        words = 0
      else if (tex(at:at) == '\' .or. tex(at:at) == '{') then
        call read_word_command(r, tex, tree, how, node, words, at)
      else
        call add_quote(tex(at:min(len(tex), at + 2)), first)
        if (first == 0) call add_letter(tex(at:at))
        at = at + max(1, first)
      end if
    end do
    r%behind = at + 1
    call advance(r, tex)
    r%depth = r%depth - 1

  contains

    subroutine open_words(text)
      character(len=*), intent(in) :: text
      call new_node(tree, some_words, words)
      call set_text(tree, words, text)
      tree%nodes(words)%how = how
      call append_child(tree, node, words)
    end subroutine open_words

    subroutine add_quote(text, length)               ! dashes and quotation marks of TeX. length 0: it is none
      character(len=*), intent(in) :: text
      integer, intent(out) :: length
      character(len=3), parameter :: marks(6) = ['---', '-- ', '`` ', ''''' ', '`  ', '''  ']
      character(len=3), parameter :: signs(6) = ['—', '–', '“', '”', '‘', '’']
      integer :: i, k
      length = 0
      if (scan(text(1:1), '-`''') == 0) return
      do i = 1, size(marks)
        if (index(text, trim(marks(i))) /= 1) cycle
        if (words == 0) call open_words('')
        if (tree%nodes(words)%last /= tree%length) call open_words('')
        do k = 1, 3
          call add_text(tree, words, signs(i)(k:k))
        end do
        length = len_trim(marks(i))
        return
      end do
    end subroutine add_quote

    subroutine add_letter(letter)      ! several blanks are one
      character(len=1), intent(in) :: letter
      if (words == 0) call open_words('')
      if (tree%nodes(words)%last /= tree%length) call open_words('')
      if (iachar(letter) > 32) then
        call add_text(tree, words, letter)
        if (letter == '~') tree%text(tree%length:tree%length) = ' '
      else if (iachar(letter) >= 0 .and. iachar(letter) <= 32) then
        if (tree%nodes(words)%last < tree%nodes(words)%first) then
          call add_text(tree, words, ' ')
        else if (tree%text(tree%length:tree%length) /= ' ') then
          call add_text(tree, words, ' ')
        end if
      end if
    end subroutine add_letter
  end subroutine read_words

  recursive subroutine read_inner_formula(r, tex, tree, row, at)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: row
    integer, intent(inout) :: at
    type(tex_reader) :: inside
    integer :: node
    inside = r
    inside%behind = at + 1
    inside%alphabet = 0
    inside%is_heavy = .false.
    inside%style = max(1, r%style)
    call advance(inside, tex)
    call read_list(inside, tex, tree, node)
    if (.not. is_token(inside, tex, '$')) then
      call refuse(r)
      return
    end if
    call append_child(tree, row, node)
    at = inside%last + 1
  end subroutine read_inner_formula

  recursive subroutine read_word_command(r, tex, tree, how, row, words, at)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: how, row
    integer, intent(inout) :: words, at
    type(tex_reader) :: inside
    integer :: node, face
    inside = r
    inside%behind = at
    inside%alphabet = is_plain
    call advance(inside, tex)
    node = 0
    if (inside%kind == a_character) then             ! { without a command
      call read_words(inside, tex, tree, how, node)
    else
      face = face_of(tex(inside%first:inside%last))
      if (face >= 0) then
        call advance(inside, tex)
        call read_words(inside, tex, tree, merge(how, face, face == 0), node)
      else
        call read_word_sign(inside, tex, tree, row, words, how)
      end if
    end if
    r%is_right = r%is_right .and. inside%is_right
    if (.not. r%is_right) return
    if (node > 0) call append_child(tree, row, node)
    if (node > 0) words = 0
    if (node > 0) then                               ! blanks behind a group count, those behind a command do not
      at = inside%ended
    else
      at = inside%first - merge(1, 0, inside%kind == a_command)
    end if
  end subroutine read_word_command

  recursive subroutine read_word_sign(r, tex, tree, row, words, how)       ! \%, \ldots, \'e
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: row, how
    integer, intent(inout) :: words
    character(len=*), parameter :: accents = '`''^"~=.cvuHr'
    character(len=*), parameter :: marks = '̀́̂̈̃̄̇̌̆̋̊'
    character(len=:), allocatable :: text
    integer :: first, last, at
    at = 0
    text = ''
    if (r%first == r%last) at = scan(accents, tex(r%first:r%first))
    if (at > 0) then
      call advance(r, tex)
      call skip_word(r, tex, first, last)
      if (.not. r%is_right .and. last < first) return
      text = tex(first:last)
      if (accents(at:at) == 'c') then
        text = text//'̧'
      else
        if (at > 8) at = at - 1
        text = text//marks(2*at - 1:2*at)
      end if
      if (verify(tex(first:last), 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ') > 0) call refuse(r)
    else if (tex(r%first:r%last) == 'penalty' .or. tex(r%first:r%last) == 'TeX' .or. tex(r%first:r%last) == 'LaTeX') then
      if (tex(r%first:r%last) /= 'penalty') text = tex(r%first:r%last)
      call advance(r, tex)
    else if (scan(tex(r%first:r%first), ' ,;:!/'//achar(10)) > 0) then
      if (scan(tex(r%first:r%first), '!/') == 0) text = ' '
      call advance(r, tex)
    else
      call read_symbol(r, tex, tree, first)
      if (first > 0) text = node_text(tree, first)
    end if
    if (.not. r%is_right) return
    call new_node(tree, some_words, words)
    call set_text(tree, words, text)
    tree%nodes(words)%how = how
    call append_child(tree, row, words)
  end subroutine read_word_sign
end submodule tex_fences
