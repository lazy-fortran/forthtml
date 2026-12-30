! The published tests of the HTML standard: html_standard FOLDER, or the folder in WEB_STANDARDS, with
!   html5lib-tests                               github.com/html5lib/html5lib-tests: tokenizer, encoding
!   wpt/html/syntax/parsing/resources           github.com/web-platform-tests/wpt: trees
!   wpt/url/resources                            the same: URLs, names of hosts
program html_standard
  use test_files, only: find_folder, read_text, list_files
  use tree_tests, only: test_trees
  use token_tests, only: test_tokens
  use charset_tests, only: test_charsets
  use url_tests, only: test_urls, test_names
  implicit none
  character(len=:), allocatable :: folder
  character(len=512), allocatable :: files(:)
  character(len=:), allocatable :: text
  integer :: i, passed, failed
  passed = 0
  failed = 0
  call find_folder(folder)
  call list_files(folder//'/wpt/html/syntax/parsing/resources', '.dat', files)
  do i = 1, size(files)
    if (index(files(i), '/scripted_') > 0) cycle     ! needs JavaScript
    call read_text(trim(files(i)), text)
    call test_trees(trim(files(i)), text, passed, failed)
  end do
  call report('trees', 1700)
  call list_files(folder//'/html5lib-tests/tokenizer', '.test', files)
  do i = 1, size(files)
    call read_text(trim(files(i)), text)
    call test_tokens(trim(files(i)), text, passed, failed)
  end do
  call report('tokens', 6000)
  call list_files(folder//'/html5lib-tests/encoding', '.dat', files)
  do i = 1, size(files)
    call read_text(trim(files(i)), text)
    call test_charsets(trim(files(i)), text, passed, failed)
  end do
  call report('charsets', 80)
  folder = folder//'/wpt/url/resources/'
  call read_text(folder//'urltestdata.json', text)
  call test_urls('urltestdata.json', text, passed, failed)
  call report('URLs', 1200)
  call read_text(folder//'toascii.json', text)
  call test_names('toascii.json', text, passed, failed)
  call read_text(folder//'IdnaTestV2.json', text)
  call test_names('IdnaTestV2.json', text, passed, failed)
  call report('names of hosts', 2700)

contains

  subroutine report(what, least)
    character(len=*), intent(in) :: what
    integer, intent(in) :: least
    print '(a, i0, a, i0, a)', what//': ', passed, ' passed, ', failed, ' failed'
    if (failed > 0 .or. passed < least) error stop 1
    passed = 0
  end subroutine report
end program html_standard
