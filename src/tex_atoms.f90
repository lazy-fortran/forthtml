! Single signs of a formula: letters, numbers, operators, and the commands that are only a name of one
module tex_atoms
  use tex_symbols, only: class_of, find_symbol
  use tex_tokens
  use tex_trees
  implicit none
  private
  public :: read_sign, read_symbol, append_sign

  character(len=*), parameter :: letters = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'
  character(len=*), parameter :: digits = '0123456789'

contains

  subroutine read_sign(r, tex, tree, node, is_single)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    logical, intent(in) :: is_single
    character(len=1) :: sign
    sign = tex(r%first:r%first)
    if (iachar(sign) > 127 .or. r%last > r%first) then
      call read_foreign(r, tex, tree, node)
    else if (scan(sign, digits) > 0 .or. begins_number(r, tex)) then
      call read_number(r, tex, tree, node, is_single)
      return
    else if (scan(sign, letters) > 0) then
      call new_node(tree, a_letter, node)
      call set_text(tree, node, sign)
      tree%nodes(node)%alphabet = r%alphabet
      tree%nodes(node)%is_heavy = r%is_heavy
    else
      call new_node(tree, a_sign, node)
      call set_usual(r, tree, node, sign)
      tree%nodes(node)%is_tight = r%style >= 2
    end if
    call advance(r, tex)
  end subroutine read_sign

  subroutine set_usual(r, tree, node, sign)
    type(tex_reader), intent(inout) :: r
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: node
    character(len=1), intent(in) :: sign
    select case (sign)
    case ('-')
      call set_text(tree, node, '−')
      tree%nodes(node)%class = 'b'
    case ('*')
      call set_text(tree, node, '∗')
      tree%nodes(node)%class = 'b'
    case ('+')
      call set_text(tree, node, sign)
      tree%nodes(node)%class = 'b'
    case ('=', '<', '>', ':')
      call set_text(tree, node, sign)
      tree%nodes(node)%class = 'r'
    case ('(', '[')
      call set_text(tree, node, sign)
      tree%nodes(node)%class = '('
    case (')', ']', '!', '?')
      call set_text(tree, node, sign)
      tree%nodes(node)%class = ')'
    case (',', ';')
      call set_text(tree, node, sign)
      tree%nodes(node)%class = ','
    case ('~')
      tree%nodes(node)%kind = a_space
      tree%nodes(node)%how = 5
    case ('`')
      call set_text(tree, node, '‘')
    case ('.', '/', '|', '"', '@')
      call set_text(tree, node, sign)
    case default                       ! # and all that ends a list
      call refuse(r)
    end select
  end subroutine set_usual

  subroutine read_foreign(r, tex, tree, node)        ! a sign beyond ASCII
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    integer :: code, i
    character(len=1) :: class
    code = iand(ichar(tex(r%first:r%first)), merge(31, merge(15, 7, r%last - r%first == 2), r%last - r%first == 1))
    do i = r%first + 1, r%last
      code = 64*code + iand(ichar(tex(i:i)), 63)
    end do
    class = class_of(code)
    node = 0
    if (code < 160 .or. (code >= 8203 .and. code <= 8207) .or. (code >= 8288 .and. code <= 8303) .or. code == 65039) return
    call new_node(tree, a_sign, node)
    call set_text(tree, node, tex(r%first:r%last))
    tree%nodes(node)%is_tight = r%style >= 2
    if (code >= 8242 .and. code <= 8244 .and. r%style >= 2) then           ! primes
      tree%nodes(node)%how = -1
    else if (code == 160 .or. (code >= 8192 .and. code <= 8202) .or. code == 8239 .or. code == 8287) then
      tree%nodes(node)%kind = a_space
      tree%nodes(node)%how = 5
    else if (scan(class, 'brS(),') > 0) then
      tree%nodes(node)%class = class
      if (class == 'S' .and. (code < 8747 .or. code > 8755)) tree%nodes(node)%limits = 1
    else if (code >= 11904 .and. code < 119808) then
      tree%nodes(node)%kind = some_words
    else
      tree%nodes(node)%kind = a_letter
      tree%nodes(node)%alphabet = r%alphabet
      if (class == 'o' .and. r%alphabet == 0) tree%nodes(node)%alphabet = is_plain
      tree%nodes(node)%is_heavy = r%is_heavy
    end if
  end subroutine read_foreign

  pure logical function begins_number(r, tex)        ! .5
    type(tex_reader), intent(in) :: r
    character(len=*), intent(in) :: tex
    begins_number = is_token(r, tex, '.') .and. scan(tex(min(r%last + 1, len(tex)):min(r%last + 1, len(tex))), digits) > 0
  end function begins_number

  subroutine read_number(r, tex, tree, node, is_single)
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    logical, intent(in) :: is_single
    call new_node(tree, a_number, node)
    tree%nodes(node)%alphabet = r%alphabet
    tree%nodes(node)%is_heavy = r%is_heavy
    call set_text(tree, node, tex(r%first:r%last))
    call advance(r, tex)
    if (is_single) return
    do while (r%kind == a_character)
      if (scan(tex(r%first:r%first), digits) == 0 .and. .not. begins_number(r, tex)) exit
      call add_text(tree, node, tex(r%first:r%last))
      call advance(r, tex)
    end do
  end subroutine read_number
  subroutine read_symbol(r, tex, tree, node)         ! \alpha: a command that is only the name of a sign
    type(tex_reader), intent(inout) :: r
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    integer, intent(out) :: node
    character(len=:), allocatable :: sign
    character(len=1) :: class
    logical :: is_known
    call find_symbol(tex(r%first:r%last), sign, class, is_known)
    node = 0
    if (.not. is_known) then
      call refuse(r)
      return
    end if
    call new_node(tree, a_sign, node)
    call set_text(tree, node, sign)
    call advance(r, tex)
    associate (n => tree%nodes(node))
      n%class = class
      n%is_tight = r%style >= 2
      if (sign == '′' .and. r%style >= 2) n%how = -1
      if (n%how < 0) return
      if (class == 'S') n%limits = merge(0, 1, index('∫∬∭⨌∮∯∰∱∲∳⨍∫⋯∫', sign) > 0)
      if ((class /= 'a' .and. class /= 'o') .or. is_fence(sign)) return
      n%kind = a_letter
      n%class = 'o'
      n%is_tight = .false.
      n%alphabet = r%alphabet
      if (class == 'o' .and. r%alphabet == 0) n%alphabet = is_plain
      n%is_heavy = r%is_heavy
    end associate
  end subroutine read_symbol

  pure logical function is_fence(sign)               ! that is written like a letter of TeX
    character(len=*), intent(in) :: sign
    is_fence = sign == '|' .or. sign == '/' .or. sign == '\' .or. sign == '{' .or. sign == '}' .or. sign == '‖'
  end function is_fence

  subroutine append_sign(tree, row, sign, class, how)
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: row, how
    character(len=*), intent(in) :: sign
    character(len=1), intent(in) :: class
    integer :: node
    call new_node(tree, a_sign, node)
    call set_text(tree, node, sign)
    tree%nodes(node)%class = class
    tree%nodes(node)%how = how
    call append_child(tree, row, node)
  end subroutine append_sign
end module tex_atoms
