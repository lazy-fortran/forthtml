! The declaration <!DOCTYPE ...> and whether it asks for the behaviour of old browsers.
! Source: html.spec.whatwg.org/multipage/parsing.html#doctype-state and #the-initial-insertion-mode
module html_doctypes
  use html_letters, only: is_blank, lower, lower_letter, add_text
  implicit none
  private
  public :: read_doctype, is_quirky_name

  character(len=3), parameter :: unknown_sign = achar(239)//achar(191)//achar(189)
  character(len=*), parameter :: old_beginnings(55) = [character(len=80) :: &
    '+//silmaril//dtd html pro v0r11 19970101//', '-//as//dtd html 3.0 aswedit + extensions//', &
    '-//advasoft ltd//dtd html 3.0 aswedit + extensions//', '-//ietf//dtd html 2.0 level 1//', &
    '-//ietf//dtd html 2.0 level 2//', '-//ietf//dtd html 2.0 strict level 1//', '-//ietf//dtd html 2.0 strict level 2//', &
    '-//ietf//dtd html 2.0 strict//', '-//ietf//dtd html 2.0//', '-//ietf//dtd html 2.1e//', '-//ietf//dtd html 3.0//', &
    '-//ietf//dtd html 3.2 final//', '-//ietf//dtd html 3.2//', '-//ietf//dtd html 3//', '-//ietf//dtd html level 0//', &
    '-//ietf//dtd html level 1//', '-//ietf//dtd html level 2//', '-//ietf//dtd html level 3//', &
    '-//ietf//dtd html strict level 0//', '-//ietf//dtd html strict level 1//', '-//ietf//dtd html strict level 2//', &
    '-//ietf//dtd html strict level 3//', '-//ietf//dtd html strict//', '-//ietf//dtd html//', &
    '-//metrius//dtd metrius presentational//', '-//microsoft//dtd internet explorer 2.0 html strict//', &
    '-//microsoft//dtd internet explorer 2.0 html//', '-//microsoft//dtd internet explorer 2.0 tables//', &
    '-//microsoft//dtd internet explorer 3.0 html strict//', '-//microsoft//dtd internet explorer 3.0 html//', &
    '-//microsoft//dtd internet explorer 3.0 tables//', '-//netscape comm. corp.//dtd html//', &
    '-//netscape comm. corp.//dtd strict html//', '-//o''reilly and associates//dtd html 2.0//', &
    '-//o''reilly and associates//dtd html extended 1.0//', '-//o''reilly and associates//dtd html extended relaxed 1.0//', &
    '-//sq//dtd html 2.0 hotmetal + extensions//', &
    '-//softquad software//dtd hotmetal pro 6.0::19990601::extensions to html 4.0//', &
    '-//softquad//dtd hotmetal pro 4.0::19971010::extensions to html 4.0//', '-//spyglass//dtd html 2.0 extended//', &
    '-//sun microsystems corp.//dtd hotjava html//', '-//sun microsystems corp.//dtd hotjava strict html//', &
    '-//w3c//dtd html 3 1995-03-24//', '-//w3c//dtd html 3.2 draft//', '-//w3c//dtd html 3.2 final//', &
    '-//w3c//dtd html 3.2//', '-//w3c//dtd html 3.2s draft//', '-//w3c//dtd html 4.0 frameset//', &
    '-//w3c//dtd html 4.0 transitional//', '-//w3c//dtd html experimental 19960712//', &
    '-//w3c//dtd html experimental 970421//', '-//w3c//dtd w3 html//', '-//w3o//dtd w3 html 3.0//', &
    '-//webtechs//dtd mozilla html 2.0//', '-//webtechs//dtd mozilla html//']

contains

  ! page(at:) begins behind the word doctype. The parts go to text, which gives the name as its first last signs
  subroutine read_doctype(page, at, text, n, last, public, system, is_quirky)
    character(len=*), intent(in) :: page
    integer, intent(inout) :: at, n
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(out) :: last, public(2), system(2)
    logical, intent(out) :: is_quirky
    logical :: is_public, is_right
    public = 0
    system = 0
    call skip_blanks(page, at)
    call read_word(page, at, text, n)
    last = n
    call skip_blanks(page, at)
    is_quirky = n == 0 .or. at > len(page)
    if (is_quirky .or. page(min(at, len(page)):min(at, len(page))) == '>') then
      call skip_rest(page, at)
      return
    end if
    is_quirky = .true.
    is_right = .false.
    if (at + 5 <= len(page)) then
      is_public = lower(page(at:at + 5)) == 'public'
      is_right = is_public .or. lower(page(at:at + 5)) == 'system'
    end if
    if (is_right) then
      at = at + 6
      if (is_public) then
        call read_name(page, at, text, n, public, is_right)
        if (is_right) then
          call skip_blanks(page, at)
          is_quirky = at > len(page)
          if (.not. is_quirky) is_quirky = page(at:at) /= '>'
        end if
        if (is_right .and. is_quirky) call read_name(page, at, text, n, system, is_right)
      else
        call read_name(page, at, text, n, system, is_right)
      end if
      if (is_right .and. is_quirky) then
        call skip_blanks(page, at)
        is_quirky = at > len(page)     ! what else stands behind the names does not matter
      end if
    end if
    call skip_rest(page, at)
  end subroutine read_doctype

  subroutine read_word(page, at, text, n)
    character(len=*), intent(in) :: page
    integer, intent(inout) :: at, n
    character(len=:), allocatable, intent(inout) :: text
    do while (at <= len(page))
      if (is_blank(page(at:at)) .or. page(at:at) == '>') exit
      if (page(at:at) == achar(0)) then
        call add_text(text, n, unknown_sign)
      else
        call add_text(text, n, lower_letter(page(at:at)))
      end if
      at = at + 1
    end do
  end subroutine read_word

  subroutine skip_blanks(page, at)
    character(len=*), intent(in) :: page
    integer, intent(inout) :: at
    do while (at <= len(page))
      if (.not. is_blank(page(at:at))) return
      at = at + 1
    end do
  end subroutine skip_blanks

  subroutine skip_rest(page, at)
    character(len=*), intent(in) :: page
    integer, intent(inout) :: at
    do while (at <= len(page))
      at = at + 1
      if (page(at - 1:at - 1) == '>') return
    end do
  end subroutine skip_rest

  subroutine read_name(page, at, text, n, name, is_right)        ! in quotes. A > ends it too, but then it is wrong
    character(len=*), intent(in) :: page
    integer, intent(inout) :: at, n
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(out) :: name(2)
    logical, intent(out) :: is_right
    character(len=1) :: quote
    is_right = .false.
    name = 0
    call skip_blanks(page, at)
    if (at > len(page)) return
    quote = page(at:at)
    if (quote /= '"' .and. quote /= '''') return
    at = at + 1
    name = [n + 1, n]
    do while (at <= len(page))
      if (page(at:at) == '>') exit
      is_right = page(at:at) == quote
      at = at + 1
      if (is_right) exit
      if (page(at - 1:at - 1) == achar(0)) then
        call add_text(text, n, unknown_sign)
      else
        call add_text(text, n, page(at - 1:at - 1))
      end if
    end do
    name(2) = n
  end subroutine read_name

  pure logical function is_quirky_name(public, system, has_system) result(is_quirky)
    character(len=*), intent(in) :: public, system
    logical, intent(in) :: has_system
    character(len=len(public)) :: p
    integer :: i
    is_quirky = .true.
    p = lower(public)
    if (p == '-//w3o//dtd w3 html strict 3.0//en//' .or. p == '-/w3c/dtd html 4.0 transitional/en' .or. p == 'html') return
    if (lower(system) == 'http://www.ibm.com/data/dtd/v11/ibmxhtml1-transitional.dtd') return
    do i = 1, size(old_beginnings)
      if (index(p, trim(old_beginnings(i))) == 1) return
    end do
    is_quirky = .not. (has_system .and. system /= '') .and. &
      (index(p, '-//w3c//dtd html 4.01 frameset//') == 1 .or. index(p, '-//w3c//dtd html 4.01 transitional//') == 1)
  end function is_quirky_name
end module html_doctypes
