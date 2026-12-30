! A formula of TeX as a tree. Its nodes stay in one list and its letters in one text, so reading and writing take linear time
module tex_trees
  implicit none
  private
  public :: tex_node, tex_tree, clear_formula, new_node, append_child, set_text, add_text, child_count, node_text, write_utf8
  public :: a_row, a_letter, a_number, a_sign, some_words, a_name, a_space, a_fraction, a_root, a_script, an_accent, a_style
  public :: a_grid, a_line, a_cell, hidden, a_frame, an_end
  public :: at_side, at_limits, is_plain, is_slanted, is_bold, is_double, is_script, is_fraktur, is_sans, is_mono
  public :: grid_plain, grid_pairs, grid_cases, grid_middle, grid_small

  enum, bind(c)
    enumerator :: a_row = 1, a_letter, a_number, a_sign, some_words, a_name, a_space, a_fraction, a_root, a_script, an_accent
    enumerator :: a_style, a_grid, a_line, a_cell, hidden, a_frame, an_end
  end enum
  enum, bind(c)
    enumerator :: at_side = 0, at_limits     ! where a script stands
  end enum
  enum, bind(c)                              ! alphabets. 0: the usual one, in which single letters are slanted
    enumerator :: is_plain = 1, is_slanted, is_bold, is_double, is_script, is_fraktur, is_sans, is_mono
  end enum
  enum, bind(c)                              ! columns of a grid
    enumerator :: grid_plain = 0, grid_pairs, grid_cases, grid_middle, grid_small
  end enum

  ! how:   a_space: width in eighteenths of an em. a_fraction: 1 without a line. a_style: 0 display to 3 the smallest.
  !        a_script: at_side or at_limits. an_accent: 1 below. a_grid: one of grid_. a_cell: 0 as its grid, 1 left, 2 right,
  !        3 middle, 4 and more with a line at its left. a_line: 1 with a line above. hidden: 1 no width, 2 no height.
  !        a_frame: 0 around, 1 struck out. a_sign: size of a fence in tenths of an em, 1 grows with its row, 0 does not grow,
  !        -1 a prime in a script
  ! A script has its base and two children more, of which one may be an_end: nothing
  type :: tex_node
    integer :: kind = 0, how = 0, alphabet = 0
    integer :: first = 1, last = 0           ! place of its text
    integer :: child = 0, last_child = 0, next = 0
    character(len=1) :: class = 'o'          ! see tex_symbols, and n: name of a function
    integer :: limits = 0                    ! scripts above and below: 1 in a displayed formula, 2 always
    integer :: style = 0                     ! of the cells in a grid, as that of a_style
    logical :: is_heavy = .false.            ! of \boldsymbol
    logical :: is_tight = .false.            ! in a script, or in braces of its own: no space around it
  end type tex_node

  type :: tex_tree
    type(tex_node), allocatable :: nodes(:)
    character(len=:), allocatable :: text
    integer :: count = 0, length = 0, root = 0
    integer :: tag = 0                       ! number of the equation, 0: none
  end type tex_tree

contains

  subroutine clear_formula(tree)
    type(tex_tree), intent(inout) :: tree
    if (.not. allocated(tree%nodes)) allocate (tree%nodes(256))
    if (.not. allocated(tree%text)) allocate (character(len=1024) :: tree%text)
    tree%count = 0
    tree%length = 0
    tree%root = 0
    tree%tag = 0
  end subroutine clear_formula

  subroutine new_node(tree, kind, node)
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: kind
    integer, intent(out) :: node
    type(tex_node), allocatable :: more(:)
    if (tree%count == size(tree%nodes)) then
      allocate (more(2*tree%count))
      more(1:tree%count) = tree%nodes
      call move_alloc(more, tree%nodes)
    end if
    tree%count = tree%count + 1
    node = tree%count
    tree%nodes(node) = tex_node(kind)
  end subroutine new_node

  subroutine append_child(tree, parent, node)
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: parent, node
    associate (p => tree%nodes(parent))
      if (p%child == 0) then
        p%child = node
      else
        tree%nodes(p%last_child)%next = node
      end if
      p%last_child = node
    end associate
  end subroutine append_child

  subroutine set_text(tree, node, text)
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: node
    character(len=*), intent(in) :: text
    tree%nodes(node)%first = tree%length + 1
    tree%nodes(node)%last = tree%length
    call add_text(tree, node, text)
  end subroutine set_text

  subroutine add_text(tree, node, text)              ! only to the node that got text last
    type(tex_tree), intent(inout) :: tree
    integer, intent(in) :: node
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: more
    if (tree%length + len(text) > len(tree%text)) then
      allocate (character(len=2*len(tree%text) + len(text)) :: more)
      more(1:tree%length) = tree%text(1:tree%length)
      call move_alloc(more, tree%text)
    end if
    tree%text(tree%length + 1:tree%length + len(text)) = text
    tree%length = tree%length + len(text)
    tree%nodes(node)%last = tree%length
  end subroutine add_text

  pure function node_text(tree, node) result(text)
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    character(len=tree%nodes(node)%last - tree%nodes(node)%first + 1) :: text
    text = tree%text(tree%nodes(node)%first:tree%nodes(node)%last)
  end function node_text

  pure integer function child_count(tree, node)      ! at most 2: more are never needed
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    child_count = 0
    if (tree%nodes(node)%child > 0) child_count = 1
    if (tree%nodes(node)%child /= tree%nodes(node)%last_child) child_count = 2
  end function child_count

  pure subroutine write_utf8(code, bytes, n)
    integer, intent(in) :: code
    character(len=4), intent(out) :: bytes
    integer, intent(out) :: n
    bytes = ''
    if (code < 128) then
      n = 1
      bytes(1:1) = achar(code)
    else if (code < 2048) then
      n = 2
      bytes(1:2) = char(192 + code/64)//char(128 + mod(code, 64))
    else if (code < 65536) then
      n = 3
      bytes(1:3) = char(224 + code/4096)//char(128 + mod(code/64, 64))//char(128 + mod(code, 64))
    else
      n = 4
      bytes = char(240 + code/262144)//char(128 + mod(code/4096, 64))//char(128 + mod(code/64, 64))//char(128 + mod(code, 64))
    end if
  end subroutine write_utf8
end module tex_trees
