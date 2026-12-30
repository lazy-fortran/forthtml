! Files of tests like #data / lines of the page / #encoding / name
module charset_tests
  use html_charsets, only: choose_charset, find_charset, charset_name
  use test_files, only: count_test
  implicit none
  private
  public :: test_charsets

  character(len=1), parameter :: line_end = achar(10)

contains

  subroutine test_charsets(name, text, passed, failed)
    character(len=*), intent(in) :: name, text
    integer, intent(inout) :: passed, failed
    integer :: from, middle, next, last, wanted, got
    from = index(text, '#data'//line_end)
    do while (from > 0)
      middle = index(text(from:), line_end//'#encoding'//line_end) + from - 1
      if (middle < from) exit
      last = index(text(middle + 11:), line_end) + middle + 9
      if (last < middle + 11) last = len(text)
      wanted = find_charset(text(middle + 11:last))
      ! the tests expect windows-1252 if nothing is said, which is so if a byte at the end is not UTF-8
      got = choose_charset(text(from + 6:middle)//achar(228), '')
      call count_test(wanted == got .and. wanted > 0, name, text(from + 6:middle), charset_name(wanted), charset_name(got), &
                      passed, failed)
      next = index(text(last:), '#data'//line_end)
      from = next + last - 1
      if (next == 0) exit
    end do
  end subroutine test_charsets
end module charset_tests
