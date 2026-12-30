! The alphabets of formulas: Unicode has an own sign for each letter that is bold, slanted or in another script
module tex_alphabets
  use tex_trees
  implicit none
  private
  public :: write_letters, is_slanted_alone, code_at

  ! First sign of the Latin capitals, the small letters and the digits, 0: none. By alphabet, from is_plain to is_mono, and then
  ! those of \boldsymbol
  integer, parameter :: capitals(0:8, 0:1) = reshape( &
    [0, 0, 119860, 119808, 120120, 119964, 120068, 120224, 120432, &
     119912, 119808, 119912, 119808, 120120, 120016, 120172, 120276, 120432], [9, 2])
  integer, parameter :: numbers(0:8, 0:1) = reshape( &
    [0, 0, 0, 120782, 120792, 0, 0, 120802, 120822, &
     120782, 120782, 120782, 120782, 120792, 120782, 120782, 120812, 120822], [9, 2])
  integer, parameter :: greek(0:8, 0:1) = reshape( &  ! capital alpha
    [0, 0, 120546, 120488, 0, 0, 0, 0, 0, 120604, 120488, 120604, 120488, 0, 0, 0, 120662, 0], [9, 2])
  ! Letters that Unicode had before
  integer, parameter :: gaps(24) = [119893, 119965, 119968, 119969, 119971, 119972, 119975, 119976, 119981, 119994, &
    119996, 120004, 120070, 120075, 120076, 120085, 120093, 120122, 120127, 120133, 120135, 120136, 120137, 120145]
  integer, parameter :: earlier(24) = [8462, 8492, 8496, 8497, 8459, 8464, 8466, 8499, 8475, 8495, 8458, 8500, &
    8493, 8460, 8465, 8476, 8488, 8450, 8461, 8469, 8473, 8474, 8477, 8484]

contains

  pure subroutine write_letters(tree, node, text, length)        ! text has room for 4 bytes for each byte of the node
    type(tex_tree), intent(in) :: tree
    integer, intent(in) :: node
    character(len=*), intent(inout) :: text
    integer, intent(out) :: length
    character(len=4) :: bytes
    integer :: at, n, code
    length = 0
    associate (d => tree%nodes(node))
      at = d%first
      do while (at <= d%last)
        call code_at(tree%text(at:d%last), code, n)
        at = at + n
        call write_utf8(letter_in(code, d%alphabet, merge(1, 0, d%is_heavy)), bytes, n)
        text(length + 1:length + n) = bytes(1:n)
        length = length + n
      end do
    end associate
  end subroutine write_letters

  pure subroutine code_at(text, code, n)             ! the first letter of right UTF-8 and its bytes
    character(len=*), intent(in) :: text
    integer, intent(out) :: code, n
    integer :: i
    code = ichar(text(1:1))
    n = 1
    if (code >= 192) n = 2
    if (code >= 224) n = 3
    if (code >= 240) n = 4
    if (n > 1) code = iand(code, ishft(255, -n - 1))
    n = min(n, len(text))
    do i = 2, n
      code = 64*code + iand(ichar(text(i:i)), 63)
    end do
  end subroutine code_at

  elemental integer function letter_in(code, alphabet, heavy) result(letter)
    integer, intent(in) :: code, alphabet, heavy
    integer, parameter :: variants(6) = [1013, 977, 1008, 981, 1009, 982]    ! epsilon, theta, kappa, phi, rho, pi
    integer :: first
    letter = code
    select case (code)
    case (65:90, 97:122)
      first = capitals(alphabet, heavy)
      if (first == 0) return
      letter = first + code - merge(65, 71, code < 97)
      if (any(gaps == letter)) letter = earlier(findloc(gaps, letter, 1))
    case (48:57)
      if (numbers(alphabet, heavy) > 0) letter = numbers(alphabet, heavy) + code - 48
    case (913:929, 931:937, 945:969, 8711, 8706, 1013, 977, 1008, 981, 1009, 982)
      first = greek(alphabet, heavy)
      if (first == 0) return
      if (code <= 937) letter = first + code - 913
      if (code >= 945) letter = first + 26 + code - 945
      if (code == 8711) letter = first + 25
      if (code == 8706) letter = first + 51
      if (any(variants == code)) letter = first + 51 + findloc(variants, code, 1)
    end select
  end function letter_in

  pure logical function is_slanted_alone(text)       ! a single letter that browsers slant unless told otherwise
    character(len=*), intent(in) :: text
    integer :: code, n
    is_slanted_alone = .false.
    if (len(text) == 0) return
    call code_at(text, code, n)
    if (n < len(text)) return
    is_slanted_alone = (code >= 65 .and. code <= 90) .or. (code >= 97 .and. code <= 122) .or. (code >= 913 .and. code <= 1014) &
                       .or. code == 8711 .or. code == 8706 .or. code == 305 .or. code == 567
  end function is_slanted_alone
end module tex_alphabets
