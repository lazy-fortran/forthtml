! The character sets of East Asia, whose signs have one to four bytes: encoding.spec.whatwg.org, sections 10 to 13.
! After a wrong sequence a byte below 128 is read again, so that no sequence can swallow a sign of the markup.
module html_asian_charsets
  use html_asian_tables
  use html_charset_table, only: charset_gbk, charset_gb18030, charset_big5, charset_euc_jp, charset_iso_2022_jp, charset_shift_jis, &
                                charset_euc_kr
  use html_letters, only: add_code, make_room
  implicit none
  private
  public :: is_asian, from_asian

  integer, parameter :: wrong = -1, none = -2
  integer, parameter :: in_ascii = 1, in_roman = 2, in_katakana = 3, in_lead = 4, in_trail = 5, in_escape_start = 6, in_escape = 7

  type :: jp_state                          ! of ISO-2022-JP, with the names of the standard
    integer :: now = in_ascii, output = in_ascii, lead = 0
    logical :: has_output = .false.         ! .true.: an escape sequence came last. A second one is wrong
  end type jp_state

contains

  pure logical function is_asian(charset)
    integer, intent(in) :: charset
    is_asian = any(charset == [charset_gbk, charset_gb18030, charset_big5, charset_euc_jp, charset_iso_2022_jp, &
                               charset_shift_jis, charset_euc_kr])
  end function is_asian

  subroutine from_asian(bytes, charset, text, n)
    character(len=*), intent(in) :: bytes
    integer, intent(in) :: charset
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    type(jp_state) :: state
    integer :: at, code, second, length
    logical :: was_return
    call make_room(text, n, len(bytes) + 64)
    at = 1
    was_return = .false.
    do while (at <= len(bytes) .or. state%now >= in_trail)
      second = 0
      if (charset == charset_iso_2022_jp) then
        call read_iso_2022_jp(bytes, at, state, code)
        if (code == none) cycle
      else
        code = iachar(bytes(at:at))
        length = 1
        if (code > 127) call read_sign(bytes, at, charset, code, second, length)
        at = at + length
      end if
      if (code == wrong) code = 65533
      if (code == 10 .and. was_return) then
        was_return = .false.
        cycle
      end if
      was_return = code == 13
      if (was_return) code = 10
      call add_code(text, n, code)
      if (second > 0) call add_code(text, n, second)
    end do
  end subroutine from_asian

  ! From a byte above 127 on. Two pairs of Big5 are a letter and an accent, which is second
  pure subroutine read_sign(bytes, at, charset, code, second, length)
    character(len=*), intent(in) :: bytes
    integer, intent(in) :: at, charset
    integer, intent(out) :: code, second, length
    integer :: lead, trail
    code = wrong
    second = 0
    length = 1
    lead = byte(bytes, at)
    if (charset == charset_shift_jis) then
      if (lead == 128) code = 128
      if (lead > 160 .and. lead < 224) code = 65377 + lead - 161
    else if (charset == charset_gbk .or. charset == charset_gb18030) then
      if (lead == 128) code = 8364
    end if
    if (code /= wrong .or. .not. is_lead(charset, lead) .or. at == len(bytes)) return
    trail = byte(bytes, at + 1)
    if (charset == charset_euc_jp .and. lead == 143 .and. trail > 160 .and. trail < 255) then
      call read_three(bytes, at, code, length)
    else if ((charset == charset_gbk .or. charset == charset_gb18030) .and. is_digit(trail)) then
      call read_four(bytes, at, code, length)
    else
      code = pair(charset, lead, trail)
      if (charset == charset_big5) call split_letter(lead, trail, code, second)
      if (code > 0) length = 2
      if (code == 0) call give_back(trail, 2, code, length)
    end if
  end subroutine read_sign

  pure logical function is_lead(charset, lead)
    integer, intent(in) :: charset, lead
    is_lead = lead > 128 .and. lead < 255
    if (charset == charset_euc_jp) is_lead = lead == 142 .or. lead == 143 .or. (lead > 160 .and. lead < 255)
    if (charset == charset_shift_jis) is_lead = (lead > 128 .and. lead < 160) .or. (lead > 223 .and. lead < 253)
  end function is_lead

  pure subroutine give_back(last, count, code, length)           ! the last of count bytes, if it may be markup
    integer, intent(in) :: last, count
    integer, intent(out) :: code, length
    code = wrong
    length = count
    if (last < 128) length = count - 1
  end subroutine give_back

  pure integer function pair(charset, lead, trail) result(code)  ! 0: none
    integer, intent(in) :: charset, lead, trail
    integer :: pointer
    code = 0
    if (charset == charset_big5) then
      if ((trail > 63 .and. trail < 127) .or. (trail > 160 .and. trail < 255)) &
        code = sign_of(index_big5, 157*(lead - 129) + trail - merge(64, 98, trail < 127))
    else if (charset == charset_euc_kr) then
      if (trail > 64 .and. trail < 255) code = sign_of(index_euc_kr, 190*(lead - 129) + trail - 65)
    else if (charset == charset_euc_jp) then
      if (lead == 142 .and. trail > 160 .and. trail < 224) code = 65377 + trail - 161
      if (lead > 160 .and. trail > 160 .and. trail < 255) code = sign_of(index_jis0208, 94*(lead - 161) + trail - 161)
    else if (charset == charset_shift_jis) then
      if (trail < 64 .or. trail == 127 .or. trail > 252) return
      pointer = 188*(lead - merge(129, 193, lead < 160)) + trail - merge(64, 65, trail < 127)
      if (pointer > 8835 .and. pointer < 10716) then
        code = 57344 - 8836 + pointer                            ! private signs
      else
        code = sign_of(index_jis0208, pointer)
      end if
    else
      if (trail > 63 .and. trail /= 127 .and. trail < 255) &
        code = sign_of(index_gb18030, 190*(lead - 129) + trail - merge(64, 65, trail < 127))
    end if
  end function pair

  pure subroutine split_letter(lead, trail, code, second)
    integer, intent(in) :: lead, trail
    integer, intent(inout) :: code, second
    if (lead /= 136) return
    if (trail /= 98 .and. trail /= 100 .and. trail /= 163 .and. trail /= 165) return
    code = merge(202, 234, trail < 127)
    second = merge(772, 780, trail == 98 .or. trail == 163)
  end subroutine split_letter

  pure subroutine read_three(bytes, at, code, length)            ! JIS X 0212 in EUC-JP
    character(len=*), intent(in) :: bytes
    integer, intent(in) :: at
    integer, intent(out) :: code, length
    integer :: last
    code = wrong
    length = 2
    if (at + 2 > len(bytes)) return
    last = byte(bytes, at + 2)
    code = 0
    if (last > 160 .and. last < 255) code = sign_of(index_jis0212, 94*(byte(bytes, at + 1) - 161) + last - 161)
    length = 3
    if (code == 0) call give_back(last, 3, code, length)
  end subroutine read_three

  pure subroutine read_four(bytes, at, code, length)             ! of gb18030. After an error only the first byte is gone
    character(len=*), intent(in) :: bytes
    integer, intent(in) :: at
    integer, intent(out) :: code, length
    integer :: third, last, pointer, i
    code = wrong
    length = len(bytes) - at + 1                                 ! the page ends in the sign
    if (length < 3) return
    third = byte(bytes, at + 2)
    if (third < 129 .or. third > 254) then
      length = 1
      return
    end if
    if (length < 4) return
    last = byte(bytes, at + 3)
    length = 1
    if (.not. is_digit(last)) return
    length = 4
    pointer = 12600*(byte(bytes, at) - 129) + 1260*(byte(bytes, at + 1) - 48) + 10*(third - 129) + last - 48
    if ((pointer > 39419 .and. pointer < 189000) .or. pointer > 1237575) return
    if (pointer == 7457) then
      code = 59335
      return
    end if
    i = findloc(gb18030_ranges(1, :) <= pointer, .true., dim=1, back=.true.)
    code = gb18030_ranges(2, i) + pointer - gb18030_ranges(1, i)
  end subroutine read_four

  ! One step of the machine in the standard. It also takes the end of the page as a step, where at stays behind the end
  pure subroutine read_iso_2022_jp(bytes, at, state, code)
    character(len=*), intent(in) :: bytes
    integer, intent(inout) :: at
    type(jp_state), intent(inout) :: state
    integer, intent(out) :: code
    integer :: c
    code = none
    c = 0                                                        ! the end, which each state below treats as wrong
    if (at <= len(bytes)) c = byte(bytes, at)
    if (state%now == in_escape) then
      call end_escape(c, at, state, code)
    else if (state%now == in_escape_start) then
      if (c == 36 .or. c == 40) then
        state%lead = c
        state%now = in_escape
        at = at + 1
      else
        code = wrong
        state%has_output = .false.
        state%now = state%output
      end if
    else if (c == 27) then
      if (state%now == in_trail) code = wrong
      state%now = in_escape_start
      at = at + 1
    else
      call read_plain(c, state, code)
      at = min(at, len(bytes)) + 1
    end if
  end subroutine read_iso_2022_jp

  pure subroutine end_escape(c, at, state, code)
    integer, intent(in) :: c
    integer, intent(inout) :: at
    type(jp_state), intent(inout) :: state
    integer, intent(inout) :: code
    integer :: next
    next = 0
    if (state%lead == 40 .and. c == 66) next = in_ascii
    if (state%lead == 40 .and. c == 74) next = in_roman
    if (state%lead == 40 .and. c == 73) next = in_katakana
    if (state%lead == 36 .and. (c == 64 .or. c == 66)) next = in_lead
    if (next > 0) then
      at = at + 1
      if (state%has_output) code = wrong
      state%has_output = .true.
      state%output = next
    else
      at = at - 1                                                ! the sign $ or ( is read again
      code = wrong
      state%has_output = .false.
    end if
    state%now = state%output
  end subroutine end_escape

  pure subroutine read_plain(c, state, code)                     ! no byte of an escape sequence
    integer, intent(in) :: c
    type(jp_state), intent(inout) :: state
    integer, intent(inout) :: code
    logical :: is_mark
    is_mark = c > 32 .and. c < 127
    code = wrong
    select case (state%now)
    case (in_trail)
      state%now = in_lead
      if (is_mark) code = sign_of(index_jis0208, 94*(state%lead - 33) + c - 33)
      if (code == 0) code = wrong
      return
    case (in_lead)
      if (is_mark) then
        state%lead = c
        state%now = in_trail
        code = none
      end if
    case (in_katakana)
      if (c > 32 .and. c < 96) code = 65377 + c - 33
    case default
      if (c < 128 .and. c /= 14 .and. c /= 15) code = c
      if (state%now == in_roman .and. c == 92) code = 165
      if (state%now == in_roman .and. c == 126) code = 8254
    end select
    state%has_output = .false.
  end subroutine read_plain

  pure integer function sign_of(index, pointer) result(code)
    character(len=*), intent(in) :: index
    integer, intent(in) :: pointer
    code = 0
    if (3*pointer + 3 > len(index)) return
    code = 4096*(byte(index, 3*pointer + 1) - 48) + 64*(byte(index, 3*pointer + 2) - 48) + byte(index, 3*pointer + 3) - 48
  end function sign_of

  pure integer function byte(bytes, at)
    character(len=*), intent(in) :: bytes
    integer, intent(in) :: at
    byte = iachar(bytes(at:at))
  end function byte

  pure logical function is_digit(c)
    integer, intent(in) :: c
    is_digit = c > 47 .and. c < 58
  end function is_digit
end module html_asian_charsets
