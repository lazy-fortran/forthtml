! What the tests share
module test_files
  use, intrinsic :: iso_fortran_env, only: int8
  use fortstd_bytes, only: read_file
  use fortstd_status, only: status_t
  use fortstd_string, only: string_list_t
  use fortstd_system, only: folder_list
  implicit none
  private
  public :: find_folder, read_text, list_files, count_test

contains

  subroutine find_folder(folder)
    character(len=:), allocatable, intent(out) :: folder
    integer :: length
    character(len=1024) :: name
    call get_environment_variable('WEB_STANDARDS', name, length)
    if (command_argument_count() > 0) call get_command_argument(1, name, length)
    if (length == 0) error stop 'give the folder with the published tests'
    folder = name(1:length)
  end subroutine find_folder

  subroutine read_text(name, text)
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: text
    integer(int8), allocatable :: bytes(:)
    type(status_t) :: status
    integer :: i
    call read_file(name, bytes, status)
    if (.not. status%ok()) error stop 'a test file cannot be read'
    allocate (character(len=size(bytes)) :: text)
    do i = 1, size(bytes)
      text(i:i) = achar(iand(int(bytes(i)), 255))
    end do
  end subroutine read_text

  subroutine list_files(folder, ending, files)       ! sorted, with the folder
    character(len=*), intent(in) :: folder, ending
    character(len=512), allocatable, intent(out) :: files(:)
    type(string_list_t) :: names
    integer, allocatable :: kinds(:)
    type(status_t) :: status
    integer :: i, n
    call folder_list(folder, names, kinds, status)
    if (.not. status%ok()) error stop 'a folder with tests is missing'
    call names%sort()
    allocate (files(names%n))
    n = 0
    do i = 1, names%n
      if (index(names%items(i)%s, ending, back=.true.) /= len(names%items(i)%s) - len(ending) + 1) cycle
      n = n + 1
      files(n) = folder//'/'//names%items(i)%s
    end do
    files = files(1:n)
  end subroutine list_files

  subroutine count_test(is_right, where, input, wanted, got, passed, failed)
    logical, intent(in) :: is_right
    character(len=*), intent(in) :: where, input, wanted, got
    integer, intent(inout) :: passed, failed
    if (is_right) then
      passed = passed + 1
      return
    end if
    failed = failed + 1
    if (failed > 12) return
    print '(a)', '--- '//where, input, '--- wanted', wanted, '--- got', got
  end subroutine count_test
end module test_files
