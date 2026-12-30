! Formulas in the TeX of web pages (LaTeX with the commands of AMS, Wikipedia, KaTeX and MathJax) for browsers and as plain text.
! What cannot be read is refused as a whole, so that the caller can show the TeX itself
!   call formula_to_mathml(tex, is_display, tree, out, is_right)
!   out%bytes(1:out%length) has <math>...</math> behind what was there before
! A page needs tex_style among its styles. One tree and one out for each thread are enough for all formulas
module tex_formulas
  use html_writing, only: add, add_escaped, html_text
  use mathml_writer, only: write_math
  use tex_plain, only: write_plain
  use tex_reading, only: longest_formula, read_formula
  use tex_trees, only: tex_tree
  implicit none
  private
  public :: formula_to_mathml, formula_to_plain, add_tag, tex_tree, html_text, tex_style, longest_formula

  character(len=*), parameter :: tex_style = &
    '.tex-pairs>mtr>mtd{padding:.3em 0;text-align:left}.tex-pairs>mtr>mtd:nth-child(odd){text-align:right}'// &
    '.tex-pairs>mtr>mtd:nth-child(odd):not(:first-child){padding-left:2em}'// &
    '.tex-cases>mtr>mtd{text-align:left}.tex-small>mtr>mtd{padding:.05em .25em}'// &
    '.tex-grid>mtr>mtd.tex-left{text-align:left}.tex-grid>mtr>mtd.tex-right{text-align:right}'// &
    '.tex-line{border-left:1px solid}.tex-ruled>mtd{border-top:1px solid}'// &
    '.tex-frame{border:1px solid;padding:.25em}'// &
    '.tex-struck{background:linear-gradient(to top right,transparent 47%,currentcolor 48%,currentcolor 52%,transparent 53%)}'// &
    '.tex-above{border-top:.06em solid;padding-top:.12em}.tex-below{border-bottom:.06em solid;padding-bottom:.12em}'// &
    '.tex-bold{font-weight:bold}.tex-italic{font-style:italic}.tex-mono{font-family:monospace}'// &
    '.tex-sans{font-family:sans-serif}'

contains

  subroutine formula_to_mathml(tex, is_display, tree, out, is_right)       ! not is_right: nothing was added
    character(len=*), intent(in) :: tex
    logical, intent(in) :: is_display
    type(tex_tree), intent(inout) :: tree
    type(html_text), intent(inout) :: out
    logical, intent(out) :: is_right
    call read_formula(tex, is_display, tree, is_right)
    if (.not. is_right) return
    call add(out, '<math')
    if (is_display) call add(out, ' display="block"')
    call add(out, '><semantics>')
    call write_math(tree, tree%root, out)
    call add(out, '<annotation encoding="application/x-tex">')
    call add_escaped(out, tex)
    call add(out, '</annotation></semantics></math>')
  end subroutine formula_to_mathml

  subroutine add_tag(tree, out)                      ! the number of the last formula, if tree%tag > 0
    type(tex_tree), intent(in) :: tree
    type(html_text), intent(inout) :: out
    call add(out, '<math>')
    call write_math(tree, tree%tag, out)
    call add(out, '</math>')
  end subroutine add_tag

  subroutine formula_to_plain(tex, tree, out, is_right)
    character(len=*), intent(in) :: tex
    type(tex_tree), intent(inout) :: tree
    type(html_text), intent(inout) :: out
    logical, intent(out) :: is_right
    call read_formula(tex, .true., tree, is_right)
    if (.not. is_right) return
    call write_plain(tree, tree%root, out)
    if (tree%tag == 0) return
    call add(out, ' ')
    call write_plain(tree, tree%tag, out)
  end subroutine formula_to_plain
end module tex_formulas
