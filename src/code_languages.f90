! What the languages of programs look like, by the names that pages give them
module code_languages
  implicit none
  private
  public :: code_language, find_language, has_word
  public :: is_program, is_markup, is_style, is_difference, is_settings, is_unknown

  enum, bind(c)
    enumerator :: is_unknown = 0, is_program, is_markup, is_style, is_difference, is_settings
  end enum

  type :: code_language
    integer :: kind = is_unknown
    character(len=:), allocatable :: words           ! each between blanks
    character(len=2) :: line = '', line2 = ''        ! what begins a comment up to the end of the line
    character(len=2) :: opening = '', closing = ''   ! of longer comments
    character(len=3) :: quotes = '"'''
    character(len=3) :: long_quotes = ''             ! that go on in the next line, though the others do not
    logical :: has_nested = .false.                  ! comments in comments
    logical :: has_triple = .false.                  ! """text"""
    logical :: has_escapes = .true.                  ! \" does not end a text
    logical :: ignores_case = .false.
    logical :: has_lifetimes = .false.               ! ' may be something else than a quote
    logical :: has_directives = .false.              ! #include
    logical :: has_marks = .false.                   ! @decorator
    logical :: needs_gap = .false.                   ! # begins a comment only behind a blank
    character(len=4) :: prompt = ''                  ! of a person in a recorded session, without it a line is an answer
  end type code_language

  character(len=*), parameter :: c_words = ' '// &
    'auto break case char const continue default do double else enum extern float for goto if inline int long '// &
    'register restrict return short signed sizeof static struct switch typedef union unsigned void volatile '// &
    'while bool true false NULL '
  character(len=*), parameter :: java_words = ' '// &
    'abstract assert boolean break byte case catch char class const continue default do double else enum extends '// &
    'final finally float for if implements import instanceof int interface long native new package private '// &
    'protected public return short static super switch synchronized this throw throws transient try void '// &
    'volatile while true false null var record sealed permits yield '
  character(len=*), parameter :: script_words = ' '// &
    'async await break case catch class const continue debugger default delete do else export extends false '// &
    'finally for from function get if import in instanceof let new null of return set static super switch this '// &
    'throw true try typeof undefined var void while with yield '
  character(len=*), parameter :: plus_more_words = ' '// &
    'alignas alignof catch class co_await co_return co_yield concept consteval constexpr constinit const_cast '// &
    'decltype delete dynamic_cast explicit export final friend import module mutable namespace new noexcept '// &
    'nullptr operator override private protected public reinterpret_cast requires static_assert static_cast '// &
    'template this throw try typeid typename using virtual auto '
  character(len=*), parameter :: javascript_more_words = ' '// &
    'abstract any as asserts boolean declare enum implements infer interface is keyof module namespace never '// &
    'number object private protected public readonly satisfies string symbol type unknown '
  character(len=*), parameter :: csharp_more_words = ' '// &
    'as async await base bool checked decimal delegate event explicit extern foreach get goto implicit in init '// &
    'internal is lock nameof namespace object operator out override params partial readonly ref sbyte sealed set '// &
    'sizeof stackalloc string struct typeof uint ulong unsafe ushort using value virtual when where '
  character(len=*), parameter :: swift_words = ' '// &
    'actor as associatedtype async await break case catch class continue default defer deinit do else enum '// &
    'extension fallthrough false fileprivate final for func guard if import in init inout internal is let '// &
    'mutating nil open override private protocol public repeat rethrows return self Self some static struct '// &
    'subscript super switch throw throws true try typealias var weak where while '
  character(len=*), parameter :: zig_words = ' '// &
    'align and anyerror break catch comptime const continue defer else enum errdefer error export extern false '// &
    'fn for if inline null or orelse packed pub return struct switch test true try undefined union unreachable '// &
    'usingnamespace var volatile while '
  character(len=*), parameter :: julia_words = ' '// &
    'abstract baremodule begin break catch const continue do else elseif end export false finally for function '// &
    'global if import in isa let local macro missing module mutable nothing primitive quote return struct true '// &
    'try type using where while '
  character(len=*), parameter :: makefile_words = ' '// &
    'define else endef endif export ifdef ifeq ifndef ifneq include FROM RUN CMD LABEL EXPOSE ENV ADD COPY '// &
    'ENTRYPOINT VOLUME USER WORKDIR ARG ONBUILD HEALTHCHECK if elseif endif foreach endforeach function '// &
    'endfunction macro endmacro set let in with rec inherit then do end def defmodule fn case cond proc return '// &
    'while for '
  character(len=*), parameter :: fortran_words = ' '// &
    'abstract all allocatable allocate and any assign associate asynchronous bind block call case character '// &
    'class close codimension common complex concurrent contains contiguous cycle data deallocate default '// &
    'deferred dimension do double elemental else elseif elsewhere end enddo endif endfunction endmodule '// &
    'endprogram endsubroutine endtype endwhere entry enum enumerator equivalence eqv error event exit extends '// &
    'external false final flush forall form format function generic go goto if implicit import impure in include '// &
    'inout inquire integer intent interface intrinsic is kind len local logical module namelist neqv '// &
    'non_overridable non_recursive none nopass not nullify only open operator optional or out parameter pass '// &
    'pause pointer precision print private procedure program protected public pure rank read real recursive '// &
    'result return rewind save select sequence shared stop submodule subroutine sync target then to true type '// &
    'unlock use value volatile wait where while write lt le gt ge eq ne '
  character(len=*), parameter :: sql_words = ' '// &
    'add all alter and any as asc begin between bigint boolean by cascade case cast char check column commit '// &
    'constraint create cross current_date current_timestamp cube database date decimal declare default delete '// &
    'desc distinct drop else end except exists explain false fetch filter float following for foreign from full '// &
    'function grant group having if in index inner insert int integer intersect interval into is join key '// &
    'language lateral left like limit materialized natural not null numeric offset on or order outer over '// &
    'partition preceding primary procedure range real recursive references replace return returning returns '// &
    'revoke right rollback rows schema select serial set smallint table temporary text then timestamp to '// &
    'transaction trigger true truncate union unique update using values varchar view when where window with '
  character(len=*), parameter :: ada_words = ' '// &
    'abort abs accept access all and architecture array at begin body case component constant declare delay do '// &
    'else elsif end entity entry exception exit for function generic if in is limited loop map mod new not null '// &
    'of or others out package pragma private procedure process protected raise range record rem renames return '// &
    'reverse select separate signal subtype task terminate then type until use variable wait when while with xor '
  character(len=*), parameter :: pascal_words = ' '// &
    'and array begin case const constructor div do downto else end except false finally for function if '// &
    'implementation in interface mod nil not of or procedure program property record repeat set string then to '// &
    'true try type unit until uses var while with xor '

contains

  pure logical function has_word(words, word)
    character(len=*), intent(in) :: words, word
    has_word = index(words, ' '//word//' ') > 0
  end function has_word

  ! name: the first word behind a fence, such as python3 or rust,ignore or {.fortran}
  subroutine find_language(name, language)
    character(len=*), intent(in) :: name
    type(code_language), intent(out) :: language
    character(len=:), allocatable :: short
    integer :: first, length, i
    language%words = ' '
    first = verify(name, ' {.')
    if (first == 0) return
    length = scan(name(first:), ' ,{};:=') - 1
    if (length < 0) length = len(name) - first + 1
    if (length == 0 .or. length > 20) return
    short = name(first:first + length - 1)
    do i = 1, length
      if (short(i:i) >= 'A' .and. short(i:i) <= 'Z') short(i:i) = achar(iachar(short(i:i)) + 32)
    end do
    if (index(short, 'language-') == 1 .or. index(short, 'highlight-') == 1) short = short(index(short, '-') + 1:)
    language%kind = is_program
    call family_of_c(short, language)
    if (language%kind == is_unknown) call family_of_scripts(short, language)
    if (language%kind == is_unknown) call other_programs(short, language)
    if (language%kind == is_unknown) call documents(short, language)
  end subroutine find_language

  subroutine family_of_c(name, l)      ! comments with // and /* */
    character(len=*), intent(in) :: name
    type(code_language), intent(inout) :: l
    l%kind = is_program
    l%line = '//'
    l%opening = '/*'
    l%closing = '*/'
    select case (name)
    case ('c', 'h', 'objc', 'objective-c', 'glsl', 'hlsl', 'opencl', 'cuda', 'arduino', 'c++', 'cpp', 'cxx', 'cc', 'hpp', 'cppp')
      l%has_directives = .true.
      l%words = c_words
      if (name /= 'c' .and. name /= 'h') l%words = c_words//plus_more_words
    case ('rust', 'rs')
      l%has_nested = .true.
      l%has_lifetimes = .true.
      l%long_quotes = '"'
      l%words = ' as async await break const continue crate dyn else enum extern false fn for if impl in let loop match mod '// &
        'move mut pub ref return self Self static struct super trait true type union unsafe use where while '
    case ('go', 'golang')
      l%quotes = '"''`'
      l%long_quotes = '`'
      l%words = ' break case chan const continue default defer else fallthrough for func go goto if import interface map '// &
        'package range return select struct switch type var true false nil iota '
    case ('java', 'kotlin', 'kt', 'scala', 'groovy', 'dart')
      l%has_triple = .true.
      l%has_marks = .true.
      l%words = java_words
      if (name /= 'java') l%words = java_words//'as companion data def fun given implicit in init internal is lateinit lazy '// &
        'match object open out override sealed suspend then trait type typealias val when where with '
    case ('javascript', 'js', 'jsx', 'mjs', 'node', 'typescript', 'ts', 'tsx')
      l%quotes = '"''`'
      l%long_quotes = '`'
      l%has_marks = .true.
      l%words = script_words
      if (index(name, 't') == 1) l%words = script_words//javascript_more_words
    case default
      call more_of_c(name, l)
    end select
  end subroutine family_of_c

  subroutine more_of_c(name, l)
    character(len=*), intent(in) :: name
    type(code_language), intent(inout) :: l
    select case (name)
    case ('csharp', 'c#', 'cs')
      l%has_directives = .true.
      l%words = java_words//csharp_more_words
    case ('swift')
      l%has_nested = .true.
      l%has_triple = .true.
      l%has_marks = .true.
      l%quotes = '"'
      l%words = swift_words
    case ('zig')
      l%opening = ''
      l%words = zig_words
    case ('php')
      l%line2 = '#'
      l%long_quotes = '"'''
      l%words = java_words//'and array as declare echo elseif empty endforeach endif endwhile fn foreach function global '// &
        'goto include include_once isset list match namespace or print readonly require require_once self trait unset use xor '
    case default
      l = code_language()
      l%words = ' '
    end select
  end subroutine more_of_c

  subroutine family_of_scripts(name, l)              ! comments with #
    character(len=*), intent(in) :: name
    type(code_language), intent(inout) :: l
    l%kind = is_program
    l%line = '#'
    select case (name)
    case ('python', 'python3', 'python2', 'py', 'py3', 'pycon', 'pycon3', 'ipython', 'ipython3', 'cython', 'starlark', 'sage')
      l%has_triple = .true.
      l%has_marks = .true.
      l%prompt = '>>> '
      l%words = ' and as assert async await break class continue def del elif else except False finally for from global if '// &
        'import in is lambda None nonlocal not or pass raise return True try while with yield match case '
    case ('bash', 'sh', 'shell', 'zsh', 'console', 'shell-session', 'shellsession', 'sh-session', 'terminal', 'ksh', 'fish', &
          'shellscript', 'command', 'cmd-session')
      l%needs_gap = .true.
      l%long_quotes = '"'''
      l%prompt = '$'
      l%words = ' if then else elif fi for while until do done case esac in function select time return exit export local '// &
        'readonly declare set unset shift source alias cd echo eval exec trap test '
    case ('ruby', 'rb', 'crystal')
      l%long_quotes = '"'''
      l%words = ' alias and begin break case class def defined? do else elsif end ensure false for if in module next nil not '// &
        'or redo rescue retry return self super then true undef unless until when while yield require attr_accessor '
    case ('perl', 'pl', 'raku')
      l%needs_gap = .true.
      l%long_quotes = '"'''
      l%words = ' and cmp continue do else elsif eq for foreach ge gt if last le lt my ne next no not or our package redo '// &
        'require return sub undef unless until use while xor print '
    case ('r', 'rscript', 'splus')
      l%long_quotes = '"'''
      l%words = ' break else FALSE for function if in Inf NA NaN next NULL repeat return TRUE while library '
    case default
      call more_scripts(name, l)
    end select
  end subroutine family_of_scripts

  subroutine more_scripts(name, l)
    character(len=*), intent(in) :: name
    type(code_language), intent(inout) :: l
    select case (name)
    case ('julia', 'jl', 'julia-repl', 'jldoctest')
      l%opening = '#='
      l%closing = '=#'
      l%has_nested = .true.
      l%has_triple = .true.
      l%has_lifetimes = .true.
      l%has_marks = .true.
      l%long_quotes = '"'
      l%prompt = 'juli'
      l%words = julia_words
    case ('makefile', 'make', 'mk', 'dockerfile', 'docker', 'cmake', 'nix', 'meson', 'elixir', 'ex', 'tcl', 'awk', 'gdscript', &
          'powershell', 'ps1', 'pwsh')
      l%needs_gap = name /= 'cmake'
      l%ignores_case = name == 'cmake' .or. index(name, 'p') == 1
      l%words = makefile_words
    case default
      l = code_language()
      l%words = ' '
    end select
  end subroutine more_scripts

  subroutine other_programs(name, l)
    character(len=*), intent(in) :: name
    type(code_language), intent(inout) :: l
    l%kind = is_program
    select case (name)
    case ('fortran', 'f90', 'f95', 'f03', 'f08', 'f18', 'f', 'for', 'f77', 'fortran-free', 'fortranfreeform', 'fortran90', 'fypp')
      l%line = '!'
      l%has_escapes = .false.
      l%ignores_case = .true.
      l%has_directives = .true.
      l%words = fortran_words
    case ('sql', 'postgresql', 'postgres', 'psql', 'mysql', 'sqlite', 'plpgsql', 'tsql', 'plsql')
      l%line = '--'
      l%opening = '/*'
      l%closing = '*/'
      l%long_quotes = '"'''
      l%has_escapes = .false.
      l%ignores_case = .true.
      l%words = sql_words
    case ('haskell', 'hs', 'elm', 'purescript')
      l%line = '--'
      l%opening = '{-'
      l%closing = '-}'
      l%has_nested = .true.
      l%has_lifetimes = .true.
      l%quotes = '"'''
      l%words = ' case class data default deriving do else family forall foreign if import in infix infixl infixr instance '// &
        'let module newtype of qualified then type where '
    case default
      call more_programs(name, l)
    end select
  end subroutine other_programs

  subroutine more_programs(name, l)
    character(len=*), intent(in) :: name
    type(code_language), intent(inout) :: l
    select case (name)
    case ('lua')
      l%line = '--'
      l%words = ' and break do else elseif end false for function goto if in local nil not or repeat return then true until while '
    case ('matlab', 'octave', 'm')
      l%line = '%'
      l%line2 = merge('# ', '% ', name == 'octave')
      l%has_escapes = .false.
      l%has_lifetimes = .true.
      l%words = ' break case catch classdef continue else elseif end enumeration events for function global if methods '// &
        'otherwise parfor persistent properties return spmd switch try while true false '
    case ('latex', 'tex')
      l%line = '%'
      l%quotes = ''
    case ('lisp', 'scheme', 'clojure', 'clj', 'racket', 'elisp', 'common-lisp', 'emacs-lisp')
      l%line = ';'
      l%quotes = '"'
      l%long_quotes = '"'
      l%words = ' and case cond def defn defmacro define defun defvar do else fn if lambda let loop ns or quote recur setq when '
    case ('ada', 'vhdl')
      l%line = '--'
      l%quotes = '"'
      l%ignores_case = .true.
      l%words = ada_words
    case ('pascal', 'delphi')
      l%line = '//'
      l%opening = '{'
      l%closing = '}'
      l%quotes = ''''
      l%has_escapes = .false.
      l%ignores_case = .true.
      l%words = pascal_words
    case default
      l = code_language()
      l%words = ' '
    end select
  end subroutine more_programs

  subroutine documents(name, l)
    character(len=*), intent(in) :: name
    type(code_language), intent(inout) :: l
    select case (name)
    case ('html', 'xml', 'svg', 'xhtml', 'mathml', 'vue', 'html+jinja', 'html+django', 'xslt', 'rss')
      l%kind = is_markup
      l%opening = ''
    case ('css', 'scss', 'less', 'sass')
      l%kind = is_style
      l%opening = '/*'
      l%closing = '*/'
      if (name /= 'css') l%line = '//'
    case ('diff', 'patch', 'udiff')
      l%kind = is_difference
    case ('json', 'json5', 'jsonc', 'jsonl', 'geojson')
      l%kind = is_settings
      l%quotes = '"'
      l%words = ' true false null '
      if (name /= 'json') l%line = '//'
    case ('yaml', 'yml', 'toml', 'ini', 'cfg', 'conf', 'properties', 'dosini')
      l%kind = is_settings
      l%line = '#'
      l%needs_gap = .true.
      l%has_triple = name == 'toml'
      if (name == 'ini' .or. name == 'cfg' .or. name == 'dosini') l%line2 = ';'
      l%words = ' true false null yes no on off '
    end select
  end subroutine documents
end module code_languages
