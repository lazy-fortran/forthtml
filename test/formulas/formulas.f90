! TeX for browsers and as plain text, and colours for code. What is wanted is written by hand from the rules of TeX and MathML
! and compared with the tree that parse_html reads from the result
! formulas [NUMBER of random formulas]
program formulas
  use formula_shapes, only: check_marks, shape_of, text_of
  use code_colours, only: colour_code
  use forthtml, only: html_tree, parse_html
  use tex_formulas, only: add_tag, formula_to_mathml, formula_to_plain, html_text, longest_formula, tex_tree
  implicit none
  character(len=1), parameter :: nl = new_line('a')
  type(tex_tree) :: tree
  type(html_text) :: out
  type(html_tree) :: page
  integer :: i, count, failed
  character(len=20) :: argument

  failed = 0
  call check_shapes()
  call check_grids()
  call check_refused()
  call check_plain()
  call check_code()
  call check_tag()
  count = 20000
  call get_command_argument(1, argument)
  if (argument /= '') read (argument, *) count
  call random_init(.true., .true.)
  do i = 1, count
    call try_random()
  end do
  call try_cut('\left\{\begin{array}{l|c}'// &
               '\frac{a^{2}}{b_i}&\text{if $x$ < 1 & \& 2}\\ \hline \sqrt[3]{\hat{x}''}&\mathbb{R}\end{array}\right.')
  call try_long()
  if (failed > 0) stop 1
  print '(a, i0, a)', 'formulas and code are right, also in ', count, ' random ones'

contains

  subroutine check_shapes()
    call shape('x^2', 'msup(x 2)')
    call shape('x_i^2', 'msubsup(x i 2)')
    call shape('x^2_i', 'msubsup(x i 2)')
    call shape('x^23', 'msup(x 2) 3')
    call shape('-a+b', '− a + b')
    call shape('\frac{a+b}{c}', 'mfrac({a + b} c)')
    call shape('\frac12', 'mfrac(1 2)')
    call shape('{a+b \over c}', 'mfrac({a + b} c)')
    call shape('\sqrt x+\sqrt[3]{y}', 'msqrt(x) + mroot(y 3)')
    call shape("f'(x)", 'msup(f ′) ( x )')
    call shape("f''_1", 'msubsup(f 1 ″)')
    call shape('{}_{92}^{238}U', 'msubsup({} 92 238) U')
    call shape('\sum_{i=1}^n i', 'msubsup(∑ {i = 1} n) i')
    call shape('\sum_{i=1}^n i', 'munderover(∑ {i = 1} n) i', .true.)
    call shape('\int_0^1 x', 'msubsup(∫ 0 1) x', .true.)
    call shape('\int\limits_0^1 x', 'munderover(∫ 0 1) x', .true.)
    call shape('\lim_{x\to 0}', 'munder(lim {x → 0})', .true.)
    call shape('\operatorname{rank} A', 'rank A')
    call shape('\hat x\,\vec v', 'mover(x ˆ) mover(v ⃗)')
    call shape('\underbrace{a+b}_{n}', 'munder(munder({a + b} ⏟) n)', .true.)
    call shape('\overset{!}{=}', 'mover(= !)')
    call shape('\hbar \leq \infty \cdot \Omega', 'ℏ ≤ ∞ ⋅ Ω')
    call shape('\mathbb{R}\mathcal L\mathfrak g\mathbf{B}', 'ℝ ℒ 𝔤 𝐁')
    call shape('\not= \not\in', '≠ ∉')
    call shape('1.5x', '1.5 x')
    call shape('\text{if α<b & }x', 'if α<b &  x')
    call shape('a\%\_\$ % words', 'a %_$')
    call holds('\{-1\}', '<mo form="prefix">−</mo>')             ! a sign of a number, not between two
    call holds('a-1', '<mo form="infix">−</mo>')
    call holds('a \pmod{n}', '<mspace')
    call shape('\mathtt{n\_layers}', '𝚗_𝚕𝚊𝚢𝚎𝚛𝚜')
  end subroutine check_shapes

  subroutine check_grids()
    call shape('\left( \frac ab \right]', '( mfrac(a b) ]')
    call shape('\begin{matrix}a&b\\c&d\\\end{matrix}', 'mtable(mtr(mtd(a) mtd(b)) mtr(mtd(c) mtd(d)))')
    call shape('\begin{pmatrix}1\end{pmatrix}', '( mtable(mtr(mtd(1))) )')
    call shape('\begin{cases}1&x\\0\end{cases}', '{ mtable(mtr(mtd(1) mtd(x)) mtr(mtd(0)))')
    call shape('a &= b \\ &= c', 'mtable(mtr(mtd(a) mtd(= b)) mtr(mtd() mtd(= c)))')     ! as in the source of many pages
    call shape('x^2^3', 'msup(msup(x 2) 3)')
    call shape('{\displaystyle E=mc^{2}}', 'E = m msup(c 2)')
  end subroutine check_grids

  subroutine shape(tex, wanted, is_display)
    character(len=*), intent(in) :: tex, wanted
    logical, intent(in), optional :: is_display
    character(len=:), allocatable :: found
    logical :: is_right, is_block
    is_block = .false.
    if (present(is_display)) is_block = is_display
    out%length = 0
    call formula_to_mathml(tex, is_block, tree, out, is_right)
    if (.not. is_right) then
      call compare(tex, 'refused', wanted)
      return
    end if
    call parse_html('<!doctype html><body>'//out%bytes(1:out%length), page)
    call compare(tex, shape_of(page, 'math'), wanted)
    call text_of(page, 'annotation', found)
    call compare(tex//' in the annotation', found, tex)
  end subroutine shape

  subroutine holds(tex, part)
    character(len=*), intent(in) :: tex, part
    logical :: is_right
    out%length = 0
    call formula_to_mathml(tex, .false., tree, out, is_right)
    if (index(out%bytes(1:out%length), part) == 0) call compare(tex, out%bytes(1:out%length), part)
  end subroutine holds

  subroutine check_refused()
    character(len=*), parameter :: wrong(*) = [character(len=32) :: '\frac{a}', '{x', 'x}', '\unknown', &
      '\left( x', 'x \right)', '\begin{matrix}a', '\begin{matrix}a\end{pmatrix}', '\sqrt[3', '\text{a', '\def\x{y}', &
      'x'//achar(255), 'x'//achar(192)//achar(188)]
    integer :: i
    logical :: is_right
    do i = 1, size(wrong)
      out%length = 0
      call formula_to_mathml(trim(wrong(i)), .false., tree, out, is_right)
      if (is_right) call compare(trim(wrong(i)), out%bytes(1:out%length), 'refused')
      call compare(trim(wrong(i))//' leaves nothing', repeat('x', out%length), '')
    end do
    call formula_to_mathml(repeat('x', longest_formula + 1), .false., tree, out, is_right)
    if (is_right) call compare('too long', 'read', 'refused')
    call formula_to_mathml(repeat('{', 5000)//'x'//repeat('}', 5000), .false., tree, out, is_right)
    if (is_right) call compare('too deep', 'read', 'refused')
  end subroutine check_refused

  subroutine check_plain()
    call plain('x^2+\alpha_i', 'x² + αᵢ')
    call plain('a \leq b', 'a ≤ b')
    call plain('\frac{a+b}{2}', '(a + b)/2')
    call plain('e^{-x/T_e}', 'e^(−x/Tₑ)')
    call plain('\sqrt{x+1}', '√(x + 1)')
    call plain('\mathbb{R}^n', 'ℝⁿ')
  end subroutine check_plain

  subroutine plain(tex, wanted)
    character(len=*), intent(in) :: tex, wanted
    logical :: is_right
    out%length = 0
    call formula_to_plain(tex, tree, out, is_right)
    call compare(tex//' as text', out%bytes(1:out%length), wanted)
  end subroutine plain

  subroutine check_tag()
    logical :: is_right
    out%length = 0
    call formula_to_mathml('x \tag{5.2.1}', .true., tree, out, is_right)
    out%length = 0
    if (is_right .and. tree%tag > 0) call add_tag(tree, out)
    call parse_html('<!doctype html><body>'//out%bytes(1:out%length), page)
    call compare('the number', shape_of(page, 'math'), '{( 5.2.1 )}')
  end subroutine check_tag

  subroutine check_code()                            ! c: comment, s: string, n: number, k: keyword, i and d: line in and out
    call code('fortran', 'if (x == 1.5d0) y = ''its'' ! end', 'k[if] (x == n[1.5d0]) y = s[''its''] c[! end]')
    call code('python3', 'def f(a1): # "x"', 'k[def] f(a1): c[# "x"]')
    call code('py', 'x = """a'//nl//'# b"""', 'x = s["""a'//nl//'# b"""]')
    call code('C++', 'int x = 0xff; /* a'//nl//'*/ y', 'k[int] x = n[0xff]; c[/* a'//nl//'*/] y')
    call code('rust', '"a\"b" // c', 's["a\"b"] c[// c]')
    call code('sql', 'SELECT ''a'' -- b', 'k[SELECT] s[''a''] c[-- b]')
    call code('diff', '- a'//nl//'+ b'//nl//'  c', 'd[- a]'//nl//'i[+ b]'//nl//'  c')
    call code('bash', 'if [ $a ]; then # x', 'k[if] [ $a ]; k[then] c[# x]')
    call code('nothing', 'if 1 "x" # y', 'if 1 "x" # y')
    call code('', 'if 1 <b>', 'if 1 <b>')
  end subroutine check_code

  subroutine code(name, text, wanted)
    character(len=*), intent(in) :: name, text, wanted
    character(len=:), allocatable :: found
    out%length = 0
    call colour_code(name, text, out)
    call parse_html('<!doctype html><body><pre>.'//out%bytes(1:out%length)//'</pre>', page)
    call compare(name, shape_of(page, 'pre'), '.'//wanted)
    call text_of(page, 'pre', found)
    call compare(name//', its text', found, '.'//text)
  end subroutine code

  subroutine try_random()
    character(len=*), parameter :: pieces(*) = [character(len=16) :: '{', '}', '{', '}', '^', '_', '&', '\\', '\frac', '\sqrt', &
      '[', ']', '\left(', '\right)', '\left.', '\middle|', '\begin{matrix}', '\end{matrix}', '\begin{array}{l|r}', &
      '\end{array}', '\begin{cases}', '\end{cases}', '\text{', '\hbox{$', '$', 'a', 'x', '12', '.5', '+', '=', '<', '"', '\alpha', &
      '\sum', '\int', '\limits', '\lim', '\hat', '\overline', '\underbrace', '\not', '''', '\displaystyle', '\scriptstyle', &
      '\over', '\atop', '\mathbb', '\mathrm{', '\big', '\hline', '%', '\,', '~', '\tag{1}', '\operatorname*{', 'é', '→', &
      '\', '#', '\rm', '\color{red}', '\phantom', '\overset', '\substack{', '\hspace{1em}', '\cr']
    character(len=*), parameter :: names(*) = [character(len=10) :: 'python', 'fortran', 'c++', 'rust', 'bash', 'html', 'css', &
      'json', 'yaml', 'sql', 'diff', 'julia', 'console', 'lisp', 'latex', 'haskell', 'none']
    character(len=:), allocatable :: text
    real :: r
    integer :: i, n
    call random_number(r)
    n = 1 + int(12*r)
    text = ''
    do i = 1, n
      call random_number(r)
      text = text//trim(pieces(1 + int(r*size(pieces))))
      if (r*1000 - int(r*1000) < 0.2) text = text//' '
    end do
    call try(text)
    call random_number(r)
    call same_text(trim(names(1 + int(r*size(names)))), text)
  end subroutine try_random

  subroutine try(tex)                                ! right or refused
    character(len=*), intent(in) :: tex
    character(len=:), allocatable :: fault
    logical :: is_right
    out%length = 0
    call formula_to_mathml(tex, .true., tree, out, is_right)
    if (.not. is_right) return
    call check_marks(out%bytes(1:out%length), fault)
    call compare(tex, fault, '')
    call formula_to_plain(tex, tree, out, is_right)
    if (.not. is_right) call compare(tex, 'no text', 'a text')
  end subroutine try

  subroutine same_text(name, text)
    character(len=*), intent(in) :: name, text
    character(len=:), allocatable :: found
    out%length = 0
    call colour_code(name, text, out)
    call check_marks(out%bytes(1:out%length), found)
    call compare(name//' '//text, found, '')
    call parse_html('<!doctype html><body><pre>.'//out%bytes(1:out%length)//'</pre>', page)
    call text_of(page, 'pre', found)
    call compare(name//' keeps the text', found, '.'//text)
  end subroutine same_text

  subroutine try_cut(tex)
    character(len=*), intent(in) :: tex
    integer :: i
    logical :: is_right
    call formula_to_mathml(tex, .true., tree, out, is_right)
    if (.not. is_right) call compare(tex, 'refused', 'read')
    do i = 0, len(tex)
      call try(tex(1:i))
      call try(tex(i + 1:))
    end do
  end subroutine try_cut

  ! The longest formulas and long code take milliseconds. A second is far from that, and far below what quadratic time needs
  subroutine try_long()
    character(len=*), parameter :: parts(*) = [character(len=20) :: 'x', '{}', 'x^2', '\frac ab', '\text{a}', '\left(x\right)', &
      '\hat x', 'x_{', '\sqrt', '\left(', '\text{$', '\begin{matrix}', '\\', '&', '%', '\over', '''', '\begin{array}{|l|}']
    character(len=*), parameter :: names(*) = [character(len=10) :: 'python', 'fortran', 'c', 'bash', 'html', 'css', 'yaml', 'sql']
    character(len=*), parameter :: signs(*) = [character(len=4) :: '"', '''', '/*', '"""', 'a', '1', '<!--', '<', '$(', '\', 'r#"']
    integer :: i, j
    real :: before, after
    do i = 1, size(parts)
      call cpu_time(before)
      call try(repeat(trim(parts(i)), longest_formula/len_trim(parts(i))))
      call cpu_time(after)
      if (after - before > 1) call compare('long '//trim(parts(i)), 'slow', 'fast')
    end do
    do i = 1, size(names)
      do j = 1, size(signs)
        out%length = 0
        call cpu_time(before)
        call colour_code(trim(names(i)), repeat(trim(signs(j)), 300000), out)
        call cpu_time(after)
        if (after - before > 1) call compare(trim(names(i))//' '//trim(signs(j)), 'slow', 'fast')
      end do
    end do
  end subroutine try_long

  subroutine compare(name, found, wanted)
    character(len=*), intent(in) :: name, found, wanted
    if (len(found) == len(wanted) .and. found == wanted) return
    failed = failed + 1
    if (failed < 30) print '(6a)', 'FAILS: ', name, nl//'  gives ', found, nl//'  not   ', wanted
  end subroutine compare
end program formulas
