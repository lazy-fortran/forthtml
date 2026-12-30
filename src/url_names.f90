! Names of hosts with signs beyond ASCII as they stand in the domain name system. Sources: Unicode Technical Standard 46 with the
! settings of url.spec.whatwg.org/#idna, RFC 3492 (Punycode), RFC 5892 appendix A (joiners), RFC 5893 section 2 (directions)
module url_names
  use, intrinsic :: iso_fortran_env, only: int64
  use html_letters, only: add_text, lower
  use unicode_signs
  use unicode_table, only: idna_first, idna_rule, sequence_start, sequence_codes
  implicit none
  private
  public :: name_to_ascii

  integer, parameter :: longest = 4096               ! bytes of a name. The domain name system allows 253 in its form
  integer, parameter :: most_signs = 18              ! that one sign becomes
  character(len=36), parameter :: digits = 'abcdefghijklmnopqrstuvwxyz0123456789'

contains

  subroutine name_to_ascii(name, text, n, is_right)  ! adds it to text. name is UTF-8
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    logical, intent(out) :: is_right
    integer, allocatable :: codes(:), label(:)
    integer :: count, first, last, bad_direction
    logical :: is_two_way
    is_right = len(name) <= longest
    if (.not. is_right) return
    allocate (codes(4*most_signs*len(name) + 4))
    call map_name(name, codes, count, is_right)
    if (.not. is_right) return
    call compose(codes, count)
    is_two_way = .false.
    bad_direction = 0
    first = 1
    do while (first <= count + 1)
      last = first
      do while (last <= count)
        if (codes(last) == iachar('.')) exit
        last = last + 1
      end do
      if (first > 1) call add_text(text, n, '.')
      call add_label(codes(first:last - 1), text, n, label, is_right)
      if (.not. is_right) return
      if (any_right_to_left(label)) is_two_way = .true.
      if (.not. has_direction(label)) bad_direction = bad_direction + 1
      first = last + 1
    end do
    is_right = .not. is_two_way .or. bad_direction == 0
  end subroutine name_to_ascii

  subroutine map_name(name, codes, count, is_right)
    character(len=*), intent(in) :: name
    integer, intent(inout) :: codes(:)
    integer, intent(out) :: count
    logical, intent(out) :: is_right
    integer :: at, code, rule, from, to
    count = 0
    at = 1
    is_right = .true.
    do while (at <= len(name))
      call next_code(name, at, code)
      rule = idna_rule(place_of(idna_first, code))
      select case (rule)
      case (0)
        count = count + 1
        codes(count) = code
      case (1)
        continue
      case (2)
        is_right = .false.
        return
      case (3:999999)
        from = sequence_start(rule - 2)
        to = sequence_start(rule - 1) - 1
        codes(count + 1:count + to - from + 1) = sequence_codes(from:to)
        count = count + to - from + 1
      case default
        count = count + 1
        codes(count) = code + rule - 2000000
      end select
    end do
  end subroutine map_name

  pure subroutine next_code(text, at, code)          ! of UTF-8 that has been checked
    character(len=*), intent(in) :: text
    integer, intent(inout) :: at
    integer, intent(out) :: code
    integer :: more, i
    code = iachar(text(at:at))
    more = 0
    if (code >= 192) more = 1
    if (code >= 224) more = 2
    if (code >= 240) more = 3
    if (more > 0) code = iand(code, 2**(6 - more) - 1)
    do i = 1, min(more, len(text) - at)
      code = 64*code + iand(iachar(text(at + i:at + i)), 63)
    end do
    at = at + 1 + more
    code = min(code, 1114111)
  end subroutine next_code

  ! label becomes what a reader sees
  subroutine add_label(codes, text, n, label, is_right)
    integer, intent(in) :: codes(:)
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    integer, allocatable, intent(out) :: label(:)
    logical, intent(out) :: is_right
    integer, allocatable :: again(:)
    integer :: i, count
    label = codes
    is_right = .true.
    if (starts_encoded(codes)) then
      is_right = all(codes < 128)
      if (.not. is_right) return
      call decode(codes(5:), label, is_right)
      if (is_right) is_right = size(label) > 0 .and. any(label >= 128)
      if (is_right) is_right = is_valid(label)
      if (.not. is_right) return
      allocate (again(4*size(label)))
      count = size(label)
      again(1:count) = label
      call compose(again, count)
      is_right = count == size(label)
      if (is_right) is_right = all(again(1:count) == label)
      do i = 1, size(codes)
        call add_text(text, n, achar(codes(i)))
      end do
    else if (any(codes >= 128)) then
      is_right = is_valid(codes)
      if (is_right) call encode(codes, text, n)
    else
      do i = 1, size(codes)
        call add_text(text, n, achar(codes(i)))
      end do
    end if
  end subroutine add_label

  pure logical function starts_encoded(codes) result(is)         ! with xn--
    integer, intent(in) :: codes(:)
    is = .false.
    if (size(codes) >= 4) is = all(codes(1:4) == [120, 110, 45, 45])
  end function starts_encoded

  pure logical function is_valid(codes)
    integer, intent(in) :: codes(:)
    integer :: i
    is_valid = .false.
    if (starts_encoded(codes)) return
    if (is_mark(codes(1))) return
    do i = 1, size(codes)
      if (codes(i) == iachar('.')) return
      if (idna_rule(place_of(idna_first, codes(i))) /= 0) return
      if (codes(i) == 8204 .or. codes(i) == 8205) then
        if (.not. may_join(codes, i)) return
      end if
    end do
    is_valid = .true.
  end function is_valid

  pure logical function may_join(codes, at) result(may)          ! the joiners U+200C and U+200D
    integer, intent(in) :: codes(:), at
    integer :: i, kind
    may = .false.
    if (at == 1) return
    may = combining_class(codes(at - 1)) == 9
    if (may .or. codes(at) == 8205) return
    kind = 0
    do i = at - 1, 1, -1
      kind = joining(codes(i))
      if (kind /= 4) exit
    end do
    if (kind /= 1 .and. kind /= 2) return
    kind = 0
    do i = at + 1, size(codes)
      kind = joining(codes(i))
      if (kind /= 4) exit
    end do
    may = kind == 2 .or. kind == 3
  end function may_join

  pure logical function any_right_to_left(codes) result(is)
    integer, intent(in) :: codes(:)
    integer :: i
    is = .true.
    do i = 1, size(codes)
      if (any(direction(codes(i)) == [1, 2, 3])) return
    end do
    is = .false.
  end function any_right_to_left

  pure logical function has_direction(codes) result(has)
    integer, intent(in) :: codes(:)
    integer :: i, last, kinds(size(codes))
    has = size(codes) == 0
    if (has) return
    kinds = [(direction(codes(i)), i=1, size(codes))]
    last = size(codes)
    do while (last > 1)
      if (kinds(last) /= 10) exit
      last = last - 1
    end do
    select case (kinds(1))
    case (0)
      has = .not. any(kinds >= 1 .and. kinds <= 3) .and. any(kinds(last) == [0, 4])
    case (1, 2)
      has = .not. any(kinds == 0) .and. any(kinds(last) == [1, 2, 3, 4]) .and. .not. (any(kinds == 3) .and. any(kinds == 4))
    case default
      has = .false.
    end select
  end function has_direction

  pure integer function adapted(delta, count, is_first) result(bias)
    integer, intent(in) :: delta, count
    logical, intent(in) :: is_first
    integer :: d
    d = merge(delta/700, delta/2, is_first)
    d = d + d/count
    bias = 0
    do while (d > 455)
      d = d/35
      bias = bias + 36
    end do
    bias = bias + 36*d/(d + 38)
  end function adapted

  subroutine encode(codes, text, n)
    integer, intent(in) :: codes(:)
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    integer :: i, basic, count, next, bias, code, k, t
    integer(int64) :: delta, q
    call add_text(text, n, 'xn--')
    basic = 0
    do i = 1, size(codes)
      if (codes(i) >= 128) cycle
      basic = basic + 1
      call add_text(text, n, achar(codes(i)))
    end do
    if (basic > 0) call add_text(text, n, '-')
    count = basic
    next = 128
    delta = 0
    bias = 72
    do while (count < size(codes))
      code = minval(codes, codes >= next)
      delta = delta + int(code - next, int64)*(count + 1)
      next = code
      do i = 1, size(codes)
        if (codes(i) < next) delta = delta + 1
        if (codes(i) /= next) cycle
        q = delta
        k = 36
        do
          t = min(max(k - bias, 1), 26)
          if (q < t) exit
          call add_digit(text, n, t + int(mod(q - t, int(36 - t, int64))))
          q = (q - t)/(36 - t)
          k = k + 36
        end do
        call add_digit(text, n, int(q))
        bias = adapted(int(delta), count + 1, count == basic)
        delta = 0
        count = count + 1
      end do
      delta = delta + 1
      next = next + 1
    end do
  end subroutine encode

  subroutine add_digit(text, n, value)
    character(len=:), allocatable, intent(inout) :: text
    integer, intent(inout) :: n
    integer, intent(in) :: value
    call add_text(text, n, digits(value + 1:value + 1))
  end subroutine add_digit

  subroutine decode(codes, label, is_right)
    integer, intent(in) :: codes(:)
    integer, allocatable, intent(out) :: label(:)
    logical, intent(out) :: is_right
    integer :: signs(size(codes)), count, at, i, old, weight, k, digit, t, next, bias
    is_right = .false.
    count = 0
    do at = size(codes), 1, -1
      if (codes(at) == iachar('-')) exit
    end do
    if (at == 1) return
    if (at > 0) then
      count = at - 1
      signs(1:count) = codes(1:count)
    end if
    at = at + 1
    next = 128
    bias = 72
    i = 0
    do while (at <= size(codes))
      old = i
      weight = 1
      k = 36
      do
        if (at > size(codes)) return
        digit = index(digits, lower(achar(codes(at)))) - 1
        at = at + 1
        if (digit < 0 .or. digit > (huge(i) - i)/weight) return
        i = i + digit*weight
        t = min(max(k - bias, 1), 26)
        if (digit < t) exit
        if (weight > huge(i)/(36 - t)) return
        weight = weight*(36 - t)
        k = k + 36
      end do
      bias = adapted(i - old, count + 1, old == 0)
      if (i/(count + 1) > 1114111 - next) return
      next = next + i/(count + 1)
      i = mod(i, count + 1)
      signs(i + 2:count + 1) = signs(i + 1:count)
      signs(i + 1) = next
      count = count + 1
      i = i + 1
    end do
    label = signs(1:count)
    is_right = .true.
  end subroutine decode
end module url_names
