! The published tests of the HTML standard: html_standard FOLDER, or the folder in WEB_STANDARDS, with
!   html5lib-tests                               github.com/html5lib/html5lib-tests: tokenizer, encoding
!   wpt/html/syntax/parsing/resources           github.com/web-platform-tests/wpt: trees
!   wpt/encoding                               the same: character sets of East Asia
!   wpt/url/resources                            the same: URLs, names of hosts
program html_standard
  use test_files, only: find_folder, read_text, list_files
  use tree_tests, only: test_trees
  use token_tests, only: test_tokens
  use asian_tests, only: test_signs, test_wrong_bytes, test_scripts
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
  call test_asian(folder//'/wpt/encoding/legacy-mb-')
  call report('East Asia', 60000)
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

  subroutine test_asian(place)
    character(len=*), intent(in) :: place
    character(len=*), parameter :: names(5) = [character(len=32) :: 'japanese/euc-jp/eucjp', 'japanese/iso-2022-jp/iso2022jp', &
                                               'japanese/shift_jis/sjis', 'korean/euc-kr/euckr', 'tchinese/big5/big5']
    character(len=*), parameter :: labels(5) = [character(len=16) :: 'euc-jp', 'iso-2022-jp', 'shift_jis', 'euc-kr', 'big5']
    character(len=:), allocatable :: name, script
    integer :: i
    do i = 1, size(names)
      name = trim(names(i))
      call read_text(place//name//'_chars.html', text)
      call test_signs(name, trim(labels(i)), text, passed, failed)
      call read_text(place//name//'_errors.html', text)
      call read_text(place//name//'-decode-errors.html', script)
      call test_wrong_bytes(name, trim(labels(i)), text, script, passed, failed)
    end do
    call read_text(place//'tchinese/big5/big5_chars_extra.html', text)
    call test_signs('big5 extra', 'big5', text, passed, failed)
    call read_text(place//'schinese/gb18030/gb18030-decoder.any.js', text)
    call test_scripts('gb18030', 'gb18030', text, passed, failed)
    call test_scripts('gb18030', 'gbk', text, passed, failed)
    call read_text(folder//'/wpt/encoding/iso-2022-jp-decoder.any.js', text)
    call test_scripts('iso-2022-jp', 'iso-2022-jp', text, passed, failed)
  end subroutine test_asian

  subroutine report(what, least)
    character(len=*), intent(in) :: what
    integer, intent(in) :: least
    print '(a, i0, a, i0, a)', what//': ', passed, ' passed, ', failed, ' failed'
    if (failed > 0 .or. passed < least) error stop 1
    passed = 0
  end subroutine report
end program html_standard
