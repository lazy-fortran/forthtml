! Names of signs in TeX, their signs and classes. Written by tools/tex_tables.py from the symbols of KaTeX
! (https://katex.org, MIT License, Copyright (c) 2013-2020 Khan Academy and other contributors). Do not edit.
! Classes: a letter that is slanted, o other sign, S large operator, b binary operator, r relation, ( and ) fences, a comma
module tex_symbols
  implicit none
  private
  public :: find_symbol, class_of

  integer, parameter :: longest = 19
  character(len=longest), parameter :: names(707) = [character(len=longest) :: &
    '#', '$', '%', '&', 'AA', 'AE', 'Alpha', 'And', 'BbbC', 'BbbN', 'BbbQ', 'BbbR', 'BbbZ', 'Bbbk', 'Beta', 'Box', 'Bumpeq', &
    'C', 'Cap', 'Chi', 'Colonapprox', 'Coloneq', 'Coloneqq', 'Colonsim', 'Complex', 'Cup', 'Dagger', 'Darr', 'Delta', &
    'Diamond', 'Digamma', 'Doteq', 'Downarrow', 'Earth', 'Epsilon', 'Eqcolon', 'Eqqcolon', 'Eta', 'Finv', 'Game', 'Gamma', 'H', &
    'Harr', 'Im', 'Iota', 'Join', 'Kappa', 'L', 'Lambda', 'Larr', 'Leftarrow', 'Leftrightarrow', 'Lleftarrow', 'Longleftarrow', &
    'Longleftrightarrow', 'Longrightarrow', 'Lrarr', 'Lsh', 'Mu', 'N', 'Nu', 'O', 'OE', 'Omega', 'Omicron', 'P', 'Phi', 'Pi', &
    'Psi', 'Q', 'R', 'Rarr', 'Re', 'Reals', 'Rho', 'Rightarrow', 'Rrightarrow', 'Rsh', 'S', 'Sigma', 'Subset', 'Sun', 'Supset', &
    'Tau', 'Theta', 'Uarr', 'Uparrow', 'Updownarrow', 'Upsilon', 'VERT', 'Vdash', 'Vert', 'Vvdash', 'Xi', 'Z', 'Zeta', '_', &
    'aa', 'adots', 'ae', 'alef', 'alefsym', 'aleph', 'alpha', 'amalg', 'ang', 'angle', 'approx', 'approxcolon', &
    'approxcoloncolon', 'approxeq', 'ast', 'astrosun', 'asymp', 'backepsilon', 'backprime', 'backsim', 'backsimeq', &
    'backslash', 'barwedge', 'because', 'beta', 'beth', 'between', 'bigcap', 'bigcirc', 'bigcup', 'bigodot', 'bigoplus', &
    'bigotimes', 'bigsqcup', 'bigstar', 'bigtriangledown', 'bigtriangleup', 'biguplus', 'bigvee', 'bigwedge', 'blacklozenge', &
    'blacksquare', 'blacktriangle', 'blacktriangledown', 'blacktriangleleft', 'blacktriangleright', 'bot', 'bowtie', 'boxdot', &
    'boxminus', 'boxplus', 'boxtimes', 'bull', 'bullet', 'bumpeq', 'cap', 'cdot', 'cdotp', 'cdots', 'celsius', 'centerdot', &
    'checkmark', 'chi', 'circ', 'circeq', 'circlearrowleft', 'circlearrowright', 'circledR', 'circledS', 'circledast', &
    'circledcirc', 'circleddash', 'clubs', 'clubsuit', 'cnums', 'coh', 'colon', 'colonapprox', 'coloncolon', 'coloneq', &
    'coloneqq', 'colonequals', 'colonsim', 'complement', 'cong', 'coprod', 'copyright', 'cup', 'curlyeqprec', 'curlyeqsucc', &
    'curlyvee', 'curlywedge', 'curvearrowleft', 'curvearrowright', 'dArr', 'dag', 'dagger', 'daleth', 'darr', 'dashleftarrow', &
    'dashrightarrow', 'dashv', 'dblcolon', 'ddag', 'ddagger', 'ddots', 'degree', 'delta', 'diagdown', 'diagup', 'diamond', &
    'diamonds', 'diamondsuit', 'digamma', 'div', 'divideontimes', 'doteq', 'doteqdot', 'dotplus', 'dots', 'dotsb', 'dotsc', &
    'dotsi', 'dotsm', 'dotso', 'doublebarwedge', 'doublecap', 'doublecup', 'downarrow', 'downdownarrows', 'downharpoonleft', &
    'downharpoonright', 'ell', 'empty', 'emptyset', 'epsi', 'epsilon', 'eqcirc', 'eqcolon', 'eqdef', 'eqqcolon', 'eqsim', &
    'eqslantgtr', 'eqslantless', 'equiv', 'eta', 'eth', 'euro', 'exist', 'exists', 'fallingdotseq', 'fint', 'flat', 'forall', &
    'frown', 'gamma', 'ge', 'geq', 'geqq', 'geqslant', 'gets', 'gg', 'ggg', 'gggtr', 'gimel', 'gnapprox', 'gneq', 'gneqq', &
    'gnsim', 'gt', 'gtrapprox', 'gtrdot', 'gtreqless', 'gtreqqless', 'gtrless', 'gtrsim', 'guillemotleft', 'guillemotright', &
    'gvertneqq', 'hArr', 'harr', 'hbar', 'hdots', 'hearts', 'heartsuit', 'hookleftarrow', 'hookrightarrow', 'hslash', 'i', &
    'iddots', 'idotsint', 'iff', 'iiiint', 'iiint', 'iint', 'image', 'imageof', 'imath', 'impliedby', 'implies', 'in', 'infin', &
    'infty', 'int', 'intclockwise', 'intercal', 'intop', 'iota', 'isin', 'j', 'jmath', 'join', 'kappa', 'l', 'lAngle', 'lArr', &
    'lBrace', 'lBrack', 'lVert', 'lambda', 'land', 'lang', 'langle', 'larr', 'lbrace', 'lbrack', 'lceil', 'ldotp', 'ldots', &
    'le', 'leadsto', 'leftarrow', 'leftarrowtail', 'leftharpoondown', 'leftharpoonup', 'leftleftarrows', 'leftrightarrow', &
    'leftrightarrows', 'leftrightharpoons', 'leftrightsquigarrow', 'leftsquigarrow', 'leftthreetimes', 'leq', 'leqq', &
    'leqslant', 'lessapprox', 'lessdot', 'lesseqgtr', 'lesseqqgtr', 'lessgtr', 'lesssim', 'lfloor', 'lgroup', 'lhd', 'lhook', &
    'lightning', 'll', 'llbracket', 'llcorner', 'lll', 'llless', 'llparenthesis', 'lmoustache', 'lnapprox', 'lneq', 'lneqq', &
    'lnot', 'lnsim', 'longhookleftarrow', 'longhookrightarrow', 'longleadsto', 'longleftarrow', 'longleftrightarrow', &
    'longmapsto', 'longrightarrow', 'looparrowleft', 'looparrowright', 'lor', 'lozenge', 'lparen', 'lq', 'lrArr', 'lrarr', &
    'lrcorner', 'lt', 'ltimes', 'lvert', 'lvertneqq', 'maltese', 'mapsfrom', 'mapsto', 'mathellipsis', 'mathsterling', &
    'measeq', 'measuredangle', 'mho', 'micro', 'mid', 'minuso', 'models', 'mp', 'mu', 'multimap', 'nLeftarrow', &
    'nLeftrightarrow', 'nRightarrow', 'nVDash', 'nVdash', 'nabla', 'napprox', 'natnums', 'natural', 'ncong', 'ne', 'nearrow', &
    'neg', 'neq', 'nequiv', 'nexists', 'ngeq', 'ngeqq', 'ngeqslant', 'ngg', 'ngtr', 'ni', 'nin', 'nleftarrow', &
    'nleftrightarrow', 'nleq', 'nleqq', 'nleqslant', 'nless', 'nll', 'nmid', 'nni', 'notin', 'notni', 'nparallel', 'nprec', &
    'npreceq', 'nrightarrow', 'nshortmid', 'nshortparallel', 'nsim', 'nsimeq', 'nsubset', 'nsubseteq', 'nsubseteqq', 'nsucc', &
    'nsucceq', 'nsupset', 'nsupseteq', 'nsupseteqq', 'ntriangleleft', 'ntrianglelefteq', 'ntriangleright', 'ntrianglerighteq', &
    'nu', 'nvDash', 'nvdash', 'nwarrow', 'o', 'odot', 'oe', 'ohm', 'oiiint', 'oiint', 'oint', 'ointctrclockwise', 'omega', &
    'omicron', 'ominus', 'oplus', 'origof', 'oslash', 'otimes', 'owns', 'parallel', 'partial', 'perp', 'phi', 'pi', &
    'pitchfork', 'plusmn', 'pm', 'pounds', 'prec', 'precapprox', 'preccurlyeq', 'preceq', 'precnapprox', 'precneqq', &
    'precnsim', 'precsim', 'prime', 'prod', 'propto', 'psi', 'pvint', 'qed', 'questeq', 'quotedblbase', 'quotesinglbase', &
    'rAngle', 'rArr', 'rBrace', 'rBrack', 'rVert', 'rang', 'rangle', 'rarr', 'ratio', 'rbrace', 'rbrack', 'rceil', 'real', &
    'reals', 'restriction', 'rfloor', 'rgroup', 'rhd', 'rho', 'rightarrow', 'rightarrowtail', 'rightharpoondown', &
    'rightharpoonup', 'rightleftarrows', 'rightleftharpoons', 'rightrightarrows', 'rightsquigarrow', 'rightthreetimes', &
    'risingdotseq', 'rmoustache', 'rparen', 'rq', 'rrbracket', 'rrparenthesis', 'rtimes', 'rvert', 'sdot', 'searrow', 'sect', &
    'semicolon', 'setminus', 'sharp', 'shortmid', 'shortparallel', 'sigma', 'sim', 'simcolon', 'simcoloncolon', 'simeq', &
    'smallfrown', 'smallint', 'smallsetminus', 'smallsmile', 'smile', 'spades', 'spadesuit', 'sphericalangle', 'sqcap', &
    'sqcup', 'sqsubset', 'sqsubseteq', 'sqsupset', 'sqsupseteq', 'square', 'ss', 'sslash', 'star', 'stareq', 'straightepsilon', &
    'straightphi', 'sub', 'sube', 'subset', 'subseteq', 'subseteqq', 'subsetneq', 'subsetneqq', 'succ', 'succapprox', &
    'succcurlyeq', 'succeq', 'succnapprox', 'succneqq', 'succnsim', 'succsim', 'sum', 'supe', 'supset', 'supseteq', &
    'supseteqq', 'supsetneq', 'supsetneqq', 'surd', 'swarrow', 'tau', 'textasciicircum', 'textasciitilde', 'textbackslash', &
    'textbar', 'textbardbl', 'textbraceleft', 'textbraceright', 'textbullet', 'textdagger', 'textdaggerdbl', 'textdegree', &
    'textdollar', 'textellipsis', 'textemdash', 'textendash', 'textgreater', 'textless', 'textmu', 'textohm', 'textparagraph', &
    'textpm', 'textquotedblleft', 'textquotedblright', 'textquoteleft', 'textquoteright', 'textquotesingle', 'textregistered', &
    'textsection', 'textsterling', 'texttimes', 'texttrademark', 'textunderscore', 'therefore', 'theta', 'thetasym', &
    'thickapprox', 'thicksim', 'times', 'to', 'top', 'triangle', 'triangledown', 'triangleleft', 'trianglelefteq', 'triangleq', &
    'triangleright', 'trianglerighteq', 'twoheadleftarrow', 'twoheadrightarrow', 'uArr', 'uarr', 'ulcorner', 'unlhd', 'unrhd', &
    'uparrow', 'updownarrow', 'upharpoonleft', 'upharpoonright', 'uplus', 'upsilon', 'upuparrows', 'urcorner', 'vDash', &
    'varDelta', 'varGamma', 'varLambda', 'varOmega', 'varPhi', 'varPi', 'varPsi', 'varSigma', 'varTheta', 'varUpsilon', &
    'varXi', 'varclubsuit', 'vardiamondsuit', 'varepsilon', 'varheartsuit', 'varkappa', 'varnothing', 'varointclockwise', &
    'varphi', 'varpi', 'varpropto', 'varrho', 'varsigma', 'varspadesuit', 'varsubsetneq', 'varsubsetneqq', 'varsupsetneq', &
    'varsupsetneqq', 'vartheta', 'vartriangle', 'vartriangleleft', 'vartriangleright', 'varvdots', 'vcentcolon', 'vdash', &
    'vdots', 'vee', 'veebar', 'vert', 'wedge', 'weierp', 'wp', 'wr', 'xi', 'yen', 'zeta', '{', '|', '}']
  character(len=9), parameter :: signs(707) = [character(len=9) :: &
    '#', '$', '%', '&', 'Å', 'Æ', 'Α', '&', 'ℂ', 'ℕ', 'ℚ', 'ℝ', 'ℤ', '𝕜', 'Β', '□', '≎', 'ℂ', '⋒', &
    'Χ', '∷≈', '∷−', '⩴', '∷∼', 'ℂ', '⋓', '‡', '⇓', 'Δ', '◇', 'Ϝ', '≑', '⇓', '♁', 'Ε', &
    '−∷', '⩵', 'Η', 'Ⅎ', '⅁', 'Γ', 'ℍ', '⇔', 'ℑ', 'Ι', '⋈', 'Κ', 'Ł', 'Λ', '⇐', '⇐', '⇔', '⇚', &
    '⟸', '⟺', '⟹', '⇔', '↰', 'Μ', 'ℕ', 'Ν', 'Ø', 'Œ', 'Ω', 'Ο', '¶', 'Φ', 'Π', 'Ψ', 'ℚ', 'ℝ', '⇒', &
    'ℜ', 'ℝ', 'Ρ', '⇒', '⇛', '↱', '§', 'Σ', '⋐', '☉', '⋑', 'Τ', 'Θ', '⇑', '⇑', '⇕', 'Υ', '|', &
    '⊩', '‖', '⊪', 'Ξ', 'ℤ', 'Ζ', '_', 'å', '⋰', 'æ', 'ℵ', 'ℵ', 'ℵ', 'α', '⨿', '∠', '∠', '≈', &
    '≈:', '≈∷', '≊', '∗', '☉', '≍', '϶', '‵', '∽', '⋍', '\', '⊼', '∵', 'β', 'ℶ', '≬', '⋂', &
    '◯', '⋃', '⨀', '⨁', '⨂', '⨆', '★', '▽', '△', '⨄', '⋁', '⋀', '⧫', '■', '▲', '▼', '◀', &
    '▶', '⊥', '⋈', '⊡', '⊟', '⊞', '⊠', '•', '∙', '≏', '∩', '⋅', '⋅', '⋯', '℃', '·', '✓', 'χ', &
    '∘', '≗', '↺', '↻', '®', 'Ⓢ', '⊛', '⊚', '⊝', '♣', '♣', 'ℂ', '⁐', ':', ':≈', '∷', '≔', '≔', &
    '≔', ':∼', '∁', '≅', '∐', '©', '∪', '⋞', '⋟', '⋎', '⋏', '↶', '↷', '⇓', '†', '†', 'ℸ', &
    '↓', '⇠', '⇢', '⊣', '∷', '‡', '‡', '⋱', '°', 'δ', '╲', '╱', '⋄', '♦', '♢', 'ϝ', '÷', '⋇', &
    '≐', '≑', '∔', '…', '⋯', '…', '⋯', '⋯', '…', '⩞', '⋒', '⋓', '↓', '⇊', '⇃', '⇂', 'ℓ', &
    '∅', '∅', 'ε', 'ϵ', '≖', '≕', '≝', '≕', '≂', '⪖', '⪕', '≡', 'η', 'ð', '€', '∃', '∃', '≒', &
    '⨍', '♭', '∀', '⌢', 'γ', '≥', '≥', '≧', '⩾', '←', '≫', '⋙', '⋙', 'ℷ', '⪊', '⪈', '≩', &
    '⋧', '>', '⪆', '⋗', '⋛', '⪌', '≷', '≳', '«', '»', '≩', '⇔', '↔', 'ℏ', '…', '♥', '♡', '↩', &
    '↪', 'ℏ', 'ı', '⋰', '∫⋯∫', '⟺', '⨌', '∭', '∬', 'ℑ', '⊷', 'ı', '⟸', '⟹', '∈', '∞', '∞', &
    '∫', '∱', '⊺', '∫', 'ι', '∈', 'ȷ', 'ȷ', '⋈', 'κ', 'ł', '⟪', '⇐', '⦃', '⟦', '‖', 'λ', '∧', &
    '⟨', '⟨', '←', '{', '[', '⌈', '.', '…', '≤', '⇝', '←', '↢', '↽', '↼', '⇇', '↔', '⇆', '⇋', &
    '↭', '⇜', '⋋', '≤', '≦', '⩽', '⪅', '⋖', '⋚', '⪋', '≶', '≲', '⌊', '⟮', '⊲', '↩', '↯', &
    '≪', '⟦', '⌞', '⋘', '⋘', '⦇', '⎰', '⪉', '⪇', '≨', '¬', '⋦', '↩', '↪', '⟿', '⟵', '⟷', &
    '⟼', '⟶', '↫', '↬', '∨', '◊', '(', '‘', '⇔', '↔', '⌟', '<', '⋉', '|', '≨', '✠', '↤', '↦', &
    '…', '£', '≞', '∡', '℧', 'µ', '∣', '⊝', '⊨', '∓', 'μ', '⊸', '⇍', '⇎', '⇏', '⊯', '⊮', '∇', &
    '≉', 'ℕ', '♮', '≇', '≠', '↗', '¬', '≠', '≢', '∄', '≱', '≧̸', '⩾̸', '≫̸', '≯', '∋', '∉', &
    '↚', '↮', '≰', '≦̸', '⩽̸', '≮', '≪̸', '∤', '∌', '∉', '∌', '∦', '⊀', '⋠', '↛', '∤', &
    '∦', '≁', '≄', '⊄', '⊈', '⫅̸', '⊁', '⋡', '⊅', '⊉', '⫆̸', '⋪', '⋬', '⋫', '⋭', 'ν', '⊭', &
    '⊬', '↖', 'ø', '⊙', 'œ', 'Ω', '∰', '∯', '∮', '∳', 'ω', 'ο', '⊖', '⊕', '⊶', '⊘', '⊗', '∋', &
    '∥', '∂', '⊥', 'ϕ', 'π', '⋔', '±', '±', '£', '≺', '⪷', '≼', '⪯', '⪹', '⪵', '⋨', '≾', '′', &
    '∏', '∝', 'ψ', '⨍', '□', '≟', '„', '‚', '⟫', '⇒', '⦄', '⟧', '‖', '⟩', '⟩', '→', '∶', '}', &
    ']', '⌉', 'ℜ', 'ℝ', '↾', '⌋', '⟯', '⊳', 'ρ', '→', '↣', '⇁', '⇀', '⇄', '⇌', '⇉', '⇝', '⋌', &
    '≓', '⎱', ')', '’', '⟧', '⦈', '⋊', '|', '⋅', '↘', '§', ';', '∖', '♯', '∣', '∥', 'σ', '∼', &
    '∼:', '∼∷', '≃', '⌢', '∫', '∖', '⌣', '⌣', '♠', '♠', '∢', '⊓', '⊔', '⊏', '⊑', '⊐', '⊒', &
    '□', 'ß', '⫽', '⋆', '≛', 'ϵ', 'ϕ', '⊂', '⊆', '⊂', '⊆', '⫅', '⊊', '⫋', '≻', '⪸', '≽', '⪰', &
    '⪺', '⪶', '⋩', '≿', '∑', '⊇', '⊃', '⊇', '⫆', '⊋', '⫌', '√', '↙', 'τ', '^', '~', '\', '|', '‖', &
    '{', '}', '•', '†', '‡', '°', '$', '…', '—', '–', '>', '<', 'µ', 'Ω', '¶', '±', '“', '”', '‘', &
    '’', '''', '®', '§', '£', '×', '™', '_', '∴', 'θ', 'ϑ', '≈', '∼', '×', '→', '⊤', '△', '▽', '◃', &
    '⊴', '≜', '▹', '⊵', '↞', '↠', '⇑', '↑', '⌜', '⊴', '⊵', '↑', '↕', '↿', '↾', '⊎', 'υ', &
    '⇈', '⌝', '⊨', '𝛥', '𝛤', '𝛬', '𝛺', '𝛷', '𝛱', '𝛹', '𝛴', '𝛩', '𝛶', '𝛯', '♣', '♦', &
    'ε', '♥', 'ϰ', '∅', '∲', 'φ', 'ϖ', '∝', 'ϱ', 'ς', '♠', '⊊', '⫋', '⊋', '⫌', 'ϑ', '△', '⊲', &
    '⊳', '⋮', ':', '⊢', '⋮', '∨', '⊻', '|', '∧', '℘', '℘', '≀', 'ξ', '¥', 'ζ', '{', '‖', '}']
  character(len=*), parameter :: classes = &
    'ooooooobooooooooroborrrroborooorroorroooooroorooorrrrrrrrrooooooooooooorooorrroororoorrroororooooooo'// &
    'oooaboorrrrborrorrobraorSbSSSSSobbSSSoooorrorbbbbbbrbbbooboabrrroobbbooorrrrrrrrorSobrrbbrrrooorrrrr'// &
    'ooooaoobooobbrrboooooobbbrrrroooaarrrrrrrraoooorSoorarrrrrrrrorrrrrrbrrrroorrroooorroooorSSSorarrroo'// &
    'SSbSaroarao(r(((ab((r(((,orrrrrrrrrrrrbrrrrbrrrr((bror((rr((rrrorrrrrrrrrrbo(orr)rb(rorroorooorrrbar'// &
    'rrrrroroorrrorrorrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrarrrobooSSSSaabbrbbrroraarbborrrrrrrroSraSoroo'// &
    ')r)))))rr)))oor))barrrrrrrrbr))o))b)bro,borrarrrrrSbrrooobbrrrroobbraarrrrrrrrrrrrrrrSrrrrrroraooooo'// &
    'oooooooooooooooooooooooooooraorrbrooobrrbrrrrr(bbrrrrbar)roooooooooooooaoaoSaaraaorrrrarrrorrobroboo'// &
    'baoa(o)'
  integer, parameter :: codes(438) = [ &
    163, 165, 167, 169, 171, 172, 174, 176, 177, 182, 183, 187, 215, 247, 305, 567, 945, 946, 947, 948, 949, 950, 951, 952, &
    953, 954, 955, 956, 957, 958, 959, 960, 961, 962, 963, 964, 965, 966, 967, 968, 969, 977, 981, 982, 1008, 1009, 1013, 1014, &
    8211, 8212, 8214, 8216, 8217, 8218, 8220, 8221, 8222, 8224, 8225, 8226, 8230, 8242, 8245, 8272, 8364, 8451, 8472, 8482, &
    8487, 8501, 8502, 8503, 8504, 8513, 8592, 8593, 8594, 8595, 8596, 8597, 8598, 8599, 8600, 8601, 8602, 8603, 8606, 8608, &
    8610, 8611, 8612, 8614, 8617, 8618, 8619, 8620, 8621, 8622, 8623, 8624, 8625, 8630, 8631, 8634, 8635, 8636, 8637, 8638, &
    8639, 8640, 8641, 8642, 8643, 8644, 8646, 8647, 8648, 8649, 8650, 8651, 8652, 8653, 8654, 8655, 8656, 8657, 8658, 8659, &
    8660, 8661, 8666, 8667, 8668, 8669, 8672, 8674, 8704, 8705, 8706, 8707, 8708, 8709, 8711, 8712, 8713, 8715, 8716, 8717, &
    8719, 8720, 8721, 8722, 8723, 8724, 8726, 8727, 8728, 8729, 8730, 8733, 8734, 8736, 8737, 8738, 8739, 8740, 8741, 8742, &
    8743, 8744, 8745, 8746, 8747, 8748, 8749, 8750, 8751, 8752, 8753, 8754, 8755, 8756, 8757, 8758, 8759, 8764, 8765, 8768, &
    8769, 8770, 8771, 8772, 8773, 8774, 8775, 8776, 8777, 8778, 8781, 8782, 8783, 8784, 8785, 8786, 8787, 8788, 8789, 8790, &
    8791, 8795, 8796, 8797, 8798, 8799, 8800, 8801, 8802, 8804, 8805, 8806, 8807, 8808, 8809, 8810, 8811, 8812, 8814, 8815, &
    8816, 8817, 8818, 8819, 8822, 8823, 8826, 8827, 8828, 8829, 8830, 8831, 8832, 8833, 8834, 8835, 8836, 8837, 8838, 8839, &
    8840, 8841, 8842, 8843, 8846, 8847, 8848, 8849, 8850, 8851, 8852, 8853, 8854, 8855, 8856, 8857, 8858, 8859, 8861, 8862, &
    8863, 8864, 8865, 8866, 8867, 8868, 8869, 8872, 8873, 8874, 8876, 8877, 8878, 8879, 8882, 8883, 8884, 8885, 8886, 8887, &
    8888, 8890, 8891, 8892, 8896, 8897, 8898, 8899, 8900, 8901, 8902, 8903, 8904, 8905, 8906, 8907, 8908, 8909, 8910, 8911, &
    8912, 8913, 8914, 8915, 8916, 8918, 8919, 8920, 8921, 8922, 8923, 8926, 8927, 8928, 8929, 8934, 8935, 8936, 8937, 8938, &
    8939, 8940, 8941, 8942, 8943, 8944, 8945, 8968, 8969, 8970, 8971, 8988, 8989, 8990, 8991, 8994, 8995, 9136, 9137, 9416, &
    9484, 9488, 9492, 9496, 9585, 9586, 9632, 9633, 9650, 9651, 9654, 9657, 9660, 9661, 9664, 9667, 9671, 9674, 9711, 9733, &
    9737, 9793, 9824, 9825, 9826, 9827, 9829, 9830, 9837, 9838, 9839, 10003, 10016, 10214, 10215, 10216, 10217, 10218, 10219, &
    10222, 10223, 10229, 10230, 10231, 10232, 10233, 10234, 10236, 10239, 10627, 10628, 10631, 10632, 10731, 10752, 10753, &
    10754, 10756, 10758, 10764, 10765, 10815, 10846, 10868, 10869, 10877, 10878, 10885, 10886, 10887, 10888, 10889, 10890, &
    10891, 10892, 10901, 10902, 10927, 10928, 10933, 10934, 10935, 10936, 10937, 10938, 10949, 10950, 10955, 10956, 11005]
  character(len=*), parameter :: code_classes = &
    'ooooooooooboobaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaroooooooooooooooroooooooooorrrrrrrrrrrrrrrrrrrrrrrror'// &
    'rrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrooooooorrrrrSSSbbbbbbboroooorrrrbbbbSSSSSSSSSrrrrrrbrrrrrrrrrrrr'// &
    'rrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrbrrrrbbbbbbbbbrbbbbrrorrrrrrrrbbbbrrrbrbSSSSbbbb'// &
    'rbbbbrbbrrbbrbbrrrrrrrrrrrrrrrroooo()()()()rr()o()()ooooorrboorbooboooooooooooooo()()()()rrrrrrrr()('// &
    ')oSSSSSSSbbrrrrrrrrrrrrrrrrrrrrrrrrrrb'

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
