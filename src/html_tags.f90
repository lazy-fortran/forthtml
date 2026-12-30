! From the name of an element to its number
module html_tags
  use html_tag_table, only: tag_names, tag_length, tag_count
  implicit none
  private
  public :: find_tag

contains

  pure integer function find_tag(name) result(tag)
    character(len=*), intent(in) :: name
    character(len=tag_length) :: key
    integer :: low, high, middle
    tag = 0
    if (len(name) > tag_length) return
    key = name
    low = 1
    high = tag_count
    do while (low < high)
      middle = (low + high)/2
      if (tag_names(middle) < key) then
        low = middle + 1
      else
        high = middle
      end if
    end do
    if (tag_names(low) == key) tag = low
  end function find_tag
end module html_tags
