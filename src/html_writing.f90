! Text that grows, for writing HTML
module html_writing
  implicit none
  private
  public :: html_text, add, add_escaped

  type :: html_text
    character(len=:), allocatable :: bytes
    integer :: length = 0              ! only so many of the bytes are used
  end type html_text

contains

  subroutine add(out, text)
    type(html_text), intent(inout) :: out
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: more
    if (.not. allocated(out%bytes)) allocate (character(len=max(4096, 2*len(text))) :: out%bytes)
    if (out%length + len(text) > len(out%bytes)) then
      allocate (character(len=2*len(out%bytes) + len(text)) :: more)
      more(1:out%length) = out%bytes(1:out%length)
      call move_alloc(more, out%bytes)
    end if
    out%bytes(out%length + 1:out%length + len(text)) = text
    out%length = out%length + len(text)
  end subroutine add

  subroutine add_escaped(out, text)                  ! other signs below a blank than the end of a line are not allowed in HTML
    type(html_text), intent(inout) :: out
    character(len=*), intent(in) :: text
    integer :: i, from
    from = 1
    do i = 1, len(text)
      if (iachar(text(i:i)) > 62 .and. iachar(text(i:i)) /= 127) cycle
      if (iachar(text(i:i)) >= 32 .and. scan(text(i:i), '<>&"''') == 0 .and. iachar(text(i:i)) /= 127) cycle
      call add(out, text(from:i - 1))
      from = i + 1
      select case (text(i:i))
      case ('<')
        call add(out, '&lt;')
      case ('>')
        call add(out, '&gt;')
      case ('&')
        call add(out, '&amp;')
      case ('"')
        call add(out, '&quot;')
      case ('''')
        call add(out, '&#39;')
      case (achar(10), achar(9))
        call add(out, text(i:i))
      case default
        call add(out, ' ')
      end select
    end do
    call add(out, text(from:))
  end subroutine add_escaped
end module html_writing
