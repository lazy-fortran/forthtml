! Properties of signs and their composed form (NFC). Source: Unicode Standard Annex 15 and section 3.12 of the standard
module unicode_signs
  use unicode_table
  implicit none
  private
  public :: compose, combining_class, is_mark, direction, joining, place_of

  integer, parameter :: hangul = 44032, leading = 4352, vowel = 4449, trailing = 4519   ! U+AC00, U+1100, U+1161, U+11A7

contains

  pure integer function place_of(table, value) result(low)       ! the last entry that is not larger, 0 if there is none
    integer, intent(in) :: table(:), value
    integer :: high, middle
    low = 0
    high = size(table)
    do while (low < high)
      middle = (low + high + 1)/2
      if (table(middle) <= value) then
        low = middle
      else
        high = middle - 1
      end if
    end do
  end function place_of

  pure integer function combining_class(code)
    integer, intent(in) :: code
    combining_class = 0
    if (code >= 768) combining_class = mod(sign_value(place_of(sign_first, code)), 256)
  end function combining_class

  pure logical function is_mark(code)
    integer, intent(in) :: code
    is_mark = mod(sign_value(place_of(sign_first, code))/256, 2) == 1
  end function is_mark

  pure integer function direction(code)              ! 0 L, 1 R, 2 AL, 3 AN, 4 EN, 5 ES, 6 CS, 7 ET, 8 ON, 9 BN, 10 NSM
    integer, intent(in) :: code
    direction = mod(sign_value(place_of(sign_first, code))/512, 16)
  end function direction

  pure integer function joining(code)                ! 0 U, 1 L, 2 D, 3 R, 4 T, 5 C
    integer, intent(in) :: code
    joining = sign_value(place_of(sign_first, code))/8192
  end function joining

  subroutine compose(codes, n)         ! codes needs room for four times as many signs
    integer, intent(inout) :: codes(:), n
    integer, allocatable :: parts(:)
    integer :: i, count
    allocate (parts(4*n))
    count = 0
    do i = 1, n
      call split(codes(i), parts, count)
    end do
    call sort_marks(parts(1:count))
    call join(parts(1:count), codes, n)
  end subroutine compose

  pure subroutine split(code, parts, count)
    integer, intent(in) :: code
    integer, intent(inout) :: parts(:), count
    integer :: at, n, rest
    rest = code - hangul
    if (rest >= 0 .and. rest < 11172) then
      parts(count + 1) = leading + rest/588
      parts(count + 2) = vowel + mod(rest, 588)/28
      parts(count + 3) = trailing + mod(rest, 28)
      count = count + merge(3, 2, mod(rest, 28) > 0)
      return
    end if
    at = place_of(split_sign, code)
    if (at > 0) then
      if (split_sign(at) == code) then
        n = split_start(at + 1) - split_start(at)
        parts(count + 1:count + n) = split_codes(split_start(at):split_start(at + 1) - 1)
        count = count + n
        return
      end if
    end if
    count = count + 1
    parts(count) = code
  end subroutine split

  pure subroutine sort_marks(codes)    ! marks behind each other by their class
    integer, intent(inout) :: codes(:)
    integer :: i, k, code, class
    do i = 2, size(codes)
      code = codes(i)
      class = combining_class(code)
      if (class == 0) cycle
      k = i - 1
      do while (k > 0)
        if (combining_class(codes(k)) <= class) exit
        codes(k + 1) = codes(k)
        k = k - 1
      end do
      codes(k + 1) = code
    end do
  end subroutine sort_marks

  pure subroutine join(parts, codes, n)
    integer, intent(in) :: parts(:)
    integer, intent(inout) :: codes(:)
    integer, intent(out) :: n
    integer :: i, start, last_class, class, whole
    n = 0
    start = 0                          ! place of the last sign of class 0
    last_class = 0
    do i = 1, size(parts)
      class = combining_class(parts(i))
      whole = -1
      if (start > 0) then
        if (start == n .or. (last_class < class .and. last_class > 0)) whole = joined(codes(start), parts(i))
      end if
      if (whole >= 0) then
        codes(start) = whole
        cycle
      end if
      n = n + 1
      codes(n) = parts(i)
      last_class = class
      if (class == 0) start = n
    end do
  end subroutine join

  pure integer function joined(first, second) result(whole)      ! -1 if there is no such sign
    integer, intent(in) :: first, second
    integer :: at
    whole = -1
    if (first >= leading .and. first < leading + 19 .and. second >= vowel .and. second < vowel + 21) then
      whole = hangul + ((first - leading)*21 + second - vowel)*28
      return
    end if
    if (first >= hangul .and. first < hangul + 11172 .and. second > trailing .and. second < trailing + 28) then
      if (mod(first - hangul, 28) == 0) whole = first + second - trailing
      return
    end if
    at = place_of(pair_first, first)
    do while (at > 0)
      if (pair_first(at) /= first) return
      if (pair_second(at) == second) whole = pair_whole(at)
      if (pair_second(at) <= second) return
      at = at - 1
    end do
  end function joined
end module unicode_signs
