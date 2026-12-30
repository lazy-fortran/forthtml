"""Writes src/tex_symbols.f90 from the symbols of KaTeX: python3 -I tools/tex_tables.py FOLDER, with symbols.js in FOLDER, taken from
https://cdn.jsdelivr.net/npm/katex@0.16.22/src/symbols.js, and the names below, which KaTeX makes in other ways or does not know"""
import json
import pathlib
import re
import sys
import unicodedata

GROUPS = {'mathord': 'a', 'textord': 'o', 'bin': 'b', 'rel': 'r', 'open': '(', 'close': ')', 'punct': ',', 'inner': 'o'}

# The class of the signs, then their names
OWN = """
S sum∑ prod∏ coprod∐ bigvee⋁ bigwedge⋀ bigcap⋂ bigcup⋃ bigsqcup⨆ biguplus⨄ bigoplus⨁ bigotimes⨂ bigodot⨀
S int∫ iint∬ iiint∭ iiiint⨌ oint∮ oiint∯ oiiint∰ smallint∫ intop∫ varointclockwise∲ ointctrclockwise∳ intclockwise∱ fint⨍
r iff⟺ implies⟹ impliedby⟸ gets← to→ ne≠ neq≠ notin∉ notni∌ isin∈ sub⊂ sube⊆ supe⊇ colonequals≔ coloneqq≔ coloneq≔ eqqcolon≕ eqcolon≕
r backepsilon϶ Coloneqq⩴ Eqqcolon⩵ dblcolon∷ vcentcolon: ratio∶ harr↔ hArr⇔ Harr⇔ lrarr↔ lrArr⇔ Lrarr⇔ rarr→ rArr⇒ Rarr⇒ larr← lArr⇐ Larr⇐ darr↓
r dArr⇓ Darr⇓ uarr↑ uArr⇑ Uarr⇑ colon: join⋈ nsubset⊄ nsupset⊅ nequiv≢ napprox≉ nsimeq≄ nll≪̸ ngg≫̸ nni∌ longleadsto⟿
r approxcolon≈: coh⁐ varpropto∝ eqdef≝ measeq≞ questeq≟ stareq≛ lhook↩ nin∉ leftsquigarrow⇜ dashrightarrow⇢ dashleftarrow⇠
r upharpoonleft↿ longhookrightarrow↪ longhookleftarrow↩ mathrel: lneqq≨ gneqq≩ Vdash⊩ rightleftarrows⇄ veebar⊻
b plusmn± sdot⋅ centerdot· bull• land∧ lor∨ cdotp⋅ bmod- amalg⨿ setminus∖ smallsetminus∖ lhd⊲ rhd⊳ unlhd⊴ unrhd⊵ sslash⫽
o alefsym ℵ alef ℵ aleph ℵ beth ℶ gimel ℷ daleth ℸ empty∅ emptyset∅ varnothing∅ infin∞ exist∃ ang∠ image ℑ real ℜ weierp ℘ sect§
o clubs♣ diamonds♦ hearts♥ spades♠ dagger† Dagger‡ ddagger‡ dag† ddag‡ N ℕ Z ℤ Q ℚ R ℝ C ℂ H ℍ natnums ℕ reals ℝ Reals ℝ cnums ℂ Complex ℂ
o copyright© pounds£ euro€ yen¥ textdegree° degree° celsius ℃ textohm Ω ohm Ω textmu µ micro µ textendash– textemdash— textbullet• textasciitilde~
o textasciicircum^ textbackslash\\ textless< textgreater> textbar| textunderscore_ textquoteleft‘ textquoteright’ textquotedblleft“
o textquotedblright” textdollar$ textellipsis… guillemotleft« guillemotright» quotedblbase„ quotesinglbase‚ l ł L Ł o ø O Ø ss ß ae æ AE Æ oe œ OE Œ
o aa å AA Å i ı j ȷ lq‘ rq’ textpm± texttimes× textregistered® texttrademark™ textquotesingle' textsection§ textparagraph¶ P¶ S§
o dots… dotsc… dotso… dotsb⋯ dotsm⋯ dotsi⋯ idotsint∫⋯∫ hdots… mathellipsis… ldots… cdots⋯ vdots⋮ ddots⋱ iddots⋰ adots⋰ hbar ℏ hslash ℏ
o Alpha Α Beta Β Epsilon Ε Zeta Ζ Eta Η Iota Ι Kappa Κ Mu Μ Nu Ν Omicron Ο Rho Ρ Tau Τ Chi Χ Digamma Ϝ thetasym ϑ checkmark✓ square□ Box□
o varheartsuit♥ vardiamondsuit♦ varspadesuit♠ varclubsuit♣ lbrace{ rbrace} flat♭ sharp♯ natural♮ varGamma 𝛤 varDelta 𝛥 varTheta 𝛩 varLambda 𝛬 varXi 𝛯 varPi 𝛱 varSigma 𝛴 varUpsilon 𝛶 varPhi 𝛷
o varPsi 𝛹 varOmega 𝛺 partial∂ nabla∇ BbbZ ℤ BbbR ℝ BbbN ℕ BbbC ℂ BbbQ ℚ qed□ blacksquare■ Diamond◇ lightning↯ Earth♁ Sun☉ astrosun☉
a imath ı jmath ȷ omicron ο epsi ε straightepsilon ϵ straightphi ϕ vartheta ϑ varkappa ϰ varrho ϱ varpi ϖ varsigma ς varphi φ phi ϕ epsilon ϵ varepsilon ε
r Coloneq∷− Eqcolon−∷ approxcoloncolon≈∷ colonapprox:≈ Colonapprox∷≈ colonsim:∼ Colonsim∷∼ simcolon∼: simcoloncolon∼∷ mapsfrom↤ ncong≇
r ngeqslant⩾̸ nleqslant⩽̸ ngeqq≧̸ nleqq≦̸ nsubseteqq⫅̸ nsupseteqq⫆̸ gvertneqq≩ lvertneqq≨ varsubsetneq⊊ varsupsetneq⊋ varsubsetneqq⫋
r varsupsetneqq⫌ nshortmid∤ nshortparallel∦ coloncolon∷ minuso⊝
S pvint⨍
o Bbbk 𝕜 VERT|
( ulcorner⌜ llcorner⌞ lBrace⦃ lang⟨ langle⟨ lvert| lVert‖ lgroup⟮ llbracket⟦ lBrack⟦ lbrack[ lparen( lAngle⟪ lmoustache⎰ llparenthesis⦇ lfloor⌊ lceil⌈
) urcorner⌝ lrcorner⌟ rBrace⦄ rang⟩ rangle⟩ rvert| rVert‖ rgroup⟯ rrbracket⟧ rBrack⟧ rbrack] rparen) rAngle⟫ rmoustache⎱ rrparenthesis⦈ rfloor⌋ rceil⌉
o vert| Vert‖ | ‖ backslash\\ textbardbl‖ { { } } $ $ % % & & _ _ # #
, ldotp. semicolon;
"""


def own():
    group = ''
    for line in OWN.strip().splitlines():
        kind, *items = line.split()
        items = iter(items)
        for item in items:
            name = re.match(r'[A-Za-z]+$|[A-Za-z]+(?=[^A-Za-z])|.', item)[0]
            sign = item[len(name):] or next(items)
            if name in ('mathrel', 'bmod'):
                continue
            yield name, sign, kind


given = (pathlib.Path(sys.argv[1]) / 'symbols.js').read_text(encoding='utf8')
names, signs = {}, {}
for mode, group, sign, name in re.findall(
        r'^defineSymbol\((\w+), \w+, ([\w-]+), ("(?:[^"\\]|\\.)*"|null), ("(?:[^"\\]|\\.)*")', given, re.M):
    if sign == 'null' or group not in GROUPS:
        continue
    sign, name = json.loads(sign), json.loads(name)
    if any(0xE000 <= ord(c) < 0xF900 for c in sign) or (mode == 'text' and name[1:] in names):
        continue                                                   # a place in the fonts of KaTeX only
    if re.fullmatch(r'\\([A-Za-z]+|.)', name):
        names[name[1:]] = sign, GROUPS[group]
    if len(sign) == 1 and ord(sign) > 127 and mode == 'math':
        signs.setdefault(ord(sign), GROUPS[group])
for name, sign, kind in own():
    names[name] = sign, kind
    if len(sign) == 1 and ord(sign) > 127:
        signs[ord(sign)] = kind
for name in ('@', ' '):
    names.pop(name, None)
for code, kind in list(signs.items()):                             # letters and spaces need no class
    if unicodedata.category(chr(code)) in ('Lu', 'Ll', 'Zs') and kind == 'o':
        del signs[code]
assert all(len(sign) <= 3 for sign, _ in names.values())


def lines(items):
    text, line = [], ''
    for i, item in enumerate(items):
        item += ', ' if i + 1 < len(items) else ']'
        if len((line + item).encode()) > 124:
            text.append(line.rstrip())
            line = ''
        line += item
    return ' &\n    '.join(text + [line])


def constant(text):
    parts = [text[i:i + 100] for i in range(0, len(text), 100)]
    return "'// &\n    '".join(parts)


order, codes = sorted(names), sorted(signs)
longest, bytes_ = max(map(len, order)), max(len(sign.encode()) for sign, _ in names.values())
quoted = lambda text: "'" + text.replace("'", "''") + "'"
out = f"""! Names of signs in TeX, their signs and classes. Written by tools/tex_tables.py from the symbols of KaTeX
! (https://katex.org, MIT License, Copyright (c) 2013-2020 Khan Academy and other contributors). Do not edit.
! Classes: a letter that is slanted, o other sign, S large operator, b binary operator, r relation, ( and ) fences, a comma
module tex_symbols
  implicit none
  private
  public :: find_symbol, class_of

  integer, parameter :: longest = {longest}
  character(len=longest), parameter :: names({len(order)}) = [character(len=longest) :: &
    {lines([quoted(n) for n in order])}
  character(len={bytes_}), parameter :: signs({len(order)}) = [character(len={bytes_}) :: &
    {lines([quoted(names[n][0]) for n in order])}
  character(len=*), parameter :: classes = &
    '{constant(''.join(names[n][1] for n in order))}'
  integer, parameter :: codes({len(codes)}) = [ &
    {lines([str(c) for c in codes])}
  character(len=*), parameter :: code_classes = &
    '{constant(''.join(signs[c] for c in codes))}'

contains

  pure subroutine find_symbol(name, sign, class, is_known)
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: sign
    character(len=1), intent(out) :: class
    logical, intent(out) :: is_known
    integer :: low, high, middle
    sign = ''
    class = 'o'
    is_known = .false.
    if (len(name) > longest) return
    low = 1
    high = size(names)
    do while (low < high)
      middle = (low + high)/2
      if (names(middle) < name) then
        low = middle + 1
      else
        high = middle
      end if
    end do
    is_known = names(low) == name
    if (.not. is_known) return
    sign = trim(signs(low))
    class = classes(low:low)
  end subroutine find_symbol

  pure character(len=1) function class_of(code)      ! of a sign beyond ASCII, a blank if it has none
    integer, intent(in) :: code
    integer :: low, high, middle
    low = 1
    high = size(codes)
    do while (low < high)
      middle = (low + high)/2
      if (codes(middle) < code) then
        low = middle + 1
      else
        high = middle
      end if
    end do
    class_of = ' '
    if (codes(low) == code) class_of = code_classes(low:low)
  end function class_of
end module tex_symbols
"""
(pathlib.Path(__file__).resolve().parent.parent / 'src' / 'tex_symbols.f90').write_text(out, encoding='utf8')
print(len(names), 'names', len(signs), 'signs')
