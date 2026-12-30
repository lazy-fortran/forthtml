! Written by tools/tables.py. Do not edit.
module html_entity_table
  implicit none
  private

  character(len=*), parameter, public :: entity_names = &
    'AEligAElig;AMPAMP;AacuteAacute;Abreve;AcircAcirc;Acy;Afr;AgraveAgrave;Alpha;Amacr;And;Aogon;Aopf;ApplyFunction;AringAring;'// &
    'Ascr;Assign;AtildeAtilde;AumlAuml;Backslash;Barv;Barwed;Bcy;Because;Bernoullis;Beta;Bfr;Bopf;Breve;Bscr;Bumpeq;CHcy;COPYCO'// &
    'PY;Cacute;Cap;CapitalDifferentialD;Cayleys;Ccaron;CcedilCcedil;Ccirc;Cconint;Cdot;Cedilla;CenterDot;Cfr;Chi;CircleDot;Circ'// &
    'leMinus;CirclePlus;CircleTimes;ClockwiseContourIntegral;CloseCurlyDoubleQuote;CloseCurlyQuote;Colon;Colone;Congruent;Conin'// &
    't;ContourIntegral;Copf;Coproduct;CounterClockwiseContourIntegral;Cross;Cscr;Cup;CupCap;DD;DDotrahd;DJcy;DScy;DZcy;Dagger;D'// &
    'arr;Dashv;Dcaron;Dcy;Del;Delta;Dfr;DiacriticalAcute;DiacriticalDot;DiacriticalDoubleAcute;DiacriticalGrave;DiacriticalTild'// &
    'e;Diamond;DifferentialD;Dopf;Dot;DotDot;DotEqual;DoubleContourIntegral;DoubleDot;DoubleDownArrow;DoubleLeftArrow;DoubleLef'// &
    'tRightArrow;DoubleLeftTee;DoubleLongLeftArrow;DoubleLongLeftRightArrow;DoubleLongRightArrow;DoubleRightArrow;DoubleRightTe'// &
    'e;DoubleUpArrow;DoubleUpDownArrow;DoubleVerticalBar;DownArrow;DownArrowBar;DownArrowUpArrow;DownBreve;DownLeftRightVector;'// &
    'DownLeftTeeVector;DownLeftVector;DownLeftVectorBar;DownRightTeeVector;DownRightVector;DownRightVectorBar;DownTee;DownTeeAr'// &
    'row;Downarrow;Dscr;Dstrok;ENG;ETHETH;EacuteEacute;Ecaron;EcircEcirc;Ecy;Edot;Efr;EgraveEgrave;Element;Emacr;EmptySmallSqua'// &
    're;EmptyVerySmallSquare;Eogon;Eopf;Epsilon;Equal;EqualTilde;Equilibrium;Escr;Esim;Eta;EumlEuml;Exists;ExponentialE;Fcy;Ffr'// &
    ';FilledSmallSquare;FilledVerySmallSquare;Fopf;ForAll;Fouriertrf;Fscr;GJcy;GTGT;Gamma;Gammad;Gbreve;Gcedil;Gcirc;Gcy;Gdot;G'// &
    'fr;Gg;Gopf;GreaterEqual;GreaterEqualLess;GreaterFullEqual;GreaterGreater;GreaterLess;GreaterSlantEqual;GreaterTilde;Gscr;G'// &
    't;HARDcy;Hacek;Hat;Hcirc;Hfr;HilbertSpace;Hopf;HorizontalLine;Hscr;Hstrok;HumpDownHump;HumpEqual;IEcy;IJlig;IOcy;IacuteIac'// &
    'ute;IcircIcirc;Icy;Idot;Ifr;IgraveIgrave;Im;Imacr;ImaginaryI;Implies;Int;Integral;Intersection;InvisibleComma;InvisibleTim'// &
    'es;Iogon;Iopf;Iota;Iscr;Itilde;Iukcy;IumlIuml;Jcirc;Jcy;Jfr;Jopf;Jscr;Jsercy;Jukcy;KHcy;KJcy;Kappa;Kcedil;Kcy;Kfr;Kopf;Ksc'// &
    'r;LJcy;LTLT;Lacute;Lambda;Lang;Laplacetrf;Larr;Lcaron;Lcedil;Lcy;LeftAngleBracket;LeftArrow;LeftArrowBar;LeftArrowRightArr'// &
    'ow;LeftCeiling;LeftDoubleBracket;LeftDownTeeVector;LeftDownVector;LeftDownVectorBar;LeftFloor;LeftRightArrow;LeftRightVect'// &
    'or;LeftTee;LeftTeeArrow;LeftTeeVector;LeftTriangle;LeftTriangleBar;LeftTriangleEqual;LeftUpDownVector;LeftUpTeeVector;Left'// &
    'UpVector;LeftUpVectorBar;LeftVector;LeftVectorBar;Leftarrow;Leftrightarrow;LessEqualGreater;LessFullEqual;LessGreater;Less'// &
    'Less;LessSlantEqual;LessTilde;Lfr;Ll;Lleftarrow;Lmidot;LongLeftArrow;LongLeftRightArrow;LongRightArrow;Longleftarrow;Longl'// &
    'eftrightarrow;Longrightarrow;Lopf;LowerLeftArrow;LowerRightArrow;Lscr;Lsh;Lstrok;Lt;Map;Mcy;MediumSpace;Mellintrf;Mfr;Minu'// &
    'sPlus;Mopf;Mscr;Mu;NJcy;Nacute;Ncaron;Ncedil;Ncy;NegativeMediumSpace;NegativeThickSpace;NegativeThinSpace;NegativeVeryThin'// &
    'Space;NestedGreaterGreater;NestedLessLess;NewLine;Nfr;NoBreak;NonBreakingSpace;Nopf;Not;NotCongruent;NotCupCap;NotDoubleVe'// &
    'rticalBar;NotElement;NotEqual;NotEqualTilde;NotExists;NotGreater;NotGreaterEqual;NotGreaterFullEqual;NotGreaterGreater;Not'// &
    'GreaterLess;NotGreaterSlantEqual;NotGreaterTilde;NotHumpDownHump;NotHumpEqual;NotLeftTriangle;NotLeftTriangleBar;NotLeftTr'// &
    'iangleEqual;NotLess;NotLessEqual;NotLessGreater;NotLessLess;NotLessSlantEqual;NotLessTilde;NotNestedGreaterGreater;NotNest'// &
    'edLessLess;NotPrecedes;NotPrecedesEqual;NotPrecedesSlantEqual;NotReverseElement;NotRightTriangle;NotRightTriangleBar;NotRi'// &
    'ghtTriangleEqual;NotSquareSubset;NotSquareSubsetEqual;NotSquareSuperset;NotSquareSupersetEqual;NotSubset;NotSubsetEqual;No'// &
    'tSucceeds;NotSucceedsEqual;NotSucceedsSlantEqual;NotSucceedsTilde;NotSuperset;NotSupersetEqual;NotTilde;NotTildeEqual;NotT'// &
    'ildeFullEqual;NotTildeTilde;NotVerticalBar;Nscr;NtildeNtilde;Nu;OElig;OacuteOacute;OcircOcirc;Ocy;Odblac;Ofr;OgraveOgrave;'// &
    'Omacr;Omega;Omicron;Oopf;OpenCurlyDoubleQuote;OpenCurlyQuote;Or;Oscr;OslashOslash;OtildeOtilde;Otimes;OumlOuml;OverBar;Ove'// &
    'rBrace;OverBracket;OverParenthesis;PartialD;Pcy;Pfr;Phi;Pi;PlusMinus;Poincareplane;Popf;Pr;Precedes;PrecedesEqual;Precedes'// &
    'SlantEqual;PrecedesTilde;Prime;Product;Proportion;Proportional;Pscr;Psi;QUOTQUOT;Qfr;Qopf;Qscr;RBarr;REGREG;Racute;Rang;Ra'// &
    'rr;Rarrtl;Rcaron;Rcedil;Rcy;Re;ReverseElement;ReverseEquilibrium;ReverseUpEquilibrium;Rfr;Rho;RightAngleBracket;RightArrow'// &
    ';RightArrowBar;RightArrowLeftArrow;RightCeiling;RightDoubleBracket;RightDownTeeVector;RightDownVector;RightDownVectorBar;R'// &
    'ightFloor;RightTee;RightTeeArrow;RightTeeVector;RightTriangle;RightTriangleBar;RightTriangleEqual;RightUpDownVector;RightU'// &
    'pTeeVector;RightUpVector;RightUpVectorBar;RightVector;RightVectorBar;Rightarrow;Ropf;RoundImplies;Rrightarrow;Rscr;Rsh;Rul'// &
    'eDelayed;SHCHcy;SHcy;SOFTcy;Sacute;Sc;Scaron;Scedil;Scirc;Scy;Sfr;ShortDownArrow;ShortLeftArrow;ShortRightArrow;ShortUpArr'// &
    'ow;Sigma;SmallCircle;Sopf;Sqrt;Square;SquareIntersection;SquareSubset;SquareSubsetEqual;SquareSuperset;SquareSupersetEqual'// &
    ';SquareUnion;Sscr;Star;Sub;Subset;SubsetEqual;Succeeds;SucceedsEqual;SucceedsSlantEqual;SucceedsTilde;SuchThat;Sum;Sup;Sup'// &
    'erset;SupersetEqual;Supset;THORNTHORN;TRADE;TSHcy;TScy;Tab;Tau;Tcaron;Tcedil;Tcy;Tfr;Therefore;Theta;ThickSpace;ThinSpace;'// &
    'Tilde;TildeEqual;TildeFullEqual;TildeTilde;Topf;TripleDot;Tscr;Tstrok;UacuteUacute;Uarr;Uarrocir;Ubrcy;Ubreve;UcircUcirc;U'// &
    'cy;Udblac;Ufr;UgraveUgrave;Umacr;UnderBar;UnderBrace;UnderBracket;UnderParenthesis;Union;UnionPlus;Uogon;Uopf;UpArrow;UpAr'// &
    'rowBar;UpArrowDownArrow;UpDownArrow;UpEquilibrium;UpTee;UpTeeArrow;Uparrow;Updownarrow;UpperLeftArrow;UpperRightArrow;Upsi'// &
    ';Upsilon;Uring;Uscr;Utilde;UumlUuml;VDash;Vbar;Vcy;Vdash;Vdashl;Vee;Verbar;Vert;VerticalBar;VerticalLine;VerticalSeparator'// &
    ';VerticalTilde;VeryThinSpace;Vfr;Vopf;Vscr;Vvdash;Wcirc;Wedge;Wfr;Wopf;Wscr;Xfr;Xi;Xopf;Xscr;YAcy;YIcy;YUcy;YacuteYacute;Y'// &
    'circ;Ycy;Yfr;Yopf;Yscr;Yuml;ZHcy;Zacute;Zcaron;Zcy;Zdot;ZeroWidthSpace;Zeta;Zfr;Zopf;Zscr;aacuteaacute;abreve;ac;acE;acd;a'// &
    'circacirc;acuteacute;acy;aeligaelig;af;afr;agraveagrave;alefsym;aleph;alpha;amacr;amalg;ampamp;and;andand;andd;andslope;an'// &
    'dv;ang;ange;angle;angmsd;angmsdaa;angmsdab;angmsdac;angmsdad;angmsdae;angmsdaf;angmsdag;angmsdah;angrt;angrtvb;angrtvbd;an'// &
    'gsph;angst;angzarr;aogon;aopf;ap;apE;apacir;ape;apid;apos;approx;approxeq;aringaring;ascr;ast;asymp;asympeq;atildeatilde;a'// &
    'umlauml;awconint;awint;bNot;backcong;backepsilon;backprime;backsim;backsimeq;barvee;barwed;barwedge;bbrk;bbrktbrk;bcong;bc'// &
    'y;bdquo;becaus;because;bemptyv;bepsi;bernou;beta;beth;between;bfr;bigcap;bigcirc;bigcup;bigodot;bigoplus;bigotimes;bigsqcu'// &
    'p;bigstar;bigtriangledown;bigtriangleup;biguplus;bigvee;bigwedge;bkarow;blacklozenge;blacksquare;blacktriangle;blacktriang'// &
    'ledown;blacktriangleleft;blacktriangleright;blank;blk12;blk14;blk34;block;bne;bnequiv;bnot;bopf;bot;bottom;bowtie;boxDL;bo'// &
    'xDR;boxDl;boxDr;boxH;boxHD;boxHU;boxHd;boxHu;boxUL;boxUR;boxUl;boxUr;boxV;boxVH;boxVL;boxVR;boxVh;boxVl;boxVr;boxbox;boxdL'// &
    ';boxdR;boxdl;boxdr;boxh;boxhD;boxhU;boxhd;boxhu;boxminus;boxplus;boxtimes;boxuL;boxuR;boxul;boxur;boxv;boxvH;boxvL;boxvR;b'// &
    'oxvh;boxvl;boxvr;bprime;breve;brvbarbrvbar;bscr;bsemi;bsim;bsime;bsol;bsolb;bsolhsub;bull;bullet;bump;bumpE;bumpe;bumpeq;c'// &
    'acute;cap;capand;capbrcup;capcap;capcup;capdot;caps;caret;caron;ccaps;ccaron;ccedilccedil;ccirc;ccups;ccupssm;cdot;cedilce'// &
    'dil;cemptyv;centcent;centerdot;cfr;chcy;check;checkmark;chi;cir;cirE;circ;circeq;circlearrowleft;circlearrowright;circledR'// &
    ';circledS;circledast;circledcirc;circleddash;cire;cirfnint;cirmid;cirscir;clubs;clubsuit;colon;colone;coloneq;comma;commat'// &
    ';comp;compfn;complement;complexes;cong;congdot;conint;copf;coprod;copycopy;copysr;crarr;cross;cscr;csub;csube;csup;csupe;c'// &
    'tdot;cudarrl;cudarrr;cuepr;cuesc;cularr;cularrp;cup;cupbrcap;cupcap;cupcup;cupdot;cupor;cups;curarr;curarrm;curlyeqprec;cu'// &
    'rlyeqsucc;curlyvee;curlywedge;currencurren;curvearrowleft;curvearrowright;cuvee;cuwed;cwconint;cwint;cylcty;dArr;dHar;dagg'// &
    'er;daleth;darr;dash;dashv;dbkarow;dblac;dcaron;dcy;dd;ddagger;ddarr;ddotseq;degdeg;delta;demptyv;dfisht;dfr;dharl;dharr;di'// &
    'am;diamond;diamondsuit;diams;die;digamma;disin;div;dividedivide;divideontimes;divonx;djcy;dlcorn;dlcrop;dollar;dopf;dot;do'// &
    'teq;doteqdot;dotminus;dotplus;dotsquare;doublebarwedge;downarrow;downdownarrows;downharpoonleft;downharpoonright;drbkarow;'// &
    'drcorn;drcrop;dscr;dscy;dsol;dstrok;dtdot;dtri;dtrif;duarr;duhar;dwangle;dzcy;dzigrarr;eDDot;eDot;eacuteeacute;easter;ecar'// &
    'on;ecir;ecircecirc;ecolon;ecy;edot;ee;efDot;efr;eg;egraveegrave;egs;egsdot;el;elinters;ell;els;elsdot;emacr;empty;emptyset'// &
    ';emptyv;emsp13;emsp14;emsp;eng;ensp;eogon;eopf;epar;eparsl;eplus;epsi;epsilon;epsiv;eqcirc;eqcolon;eqsim;eqslantgtr;eqslan'// &
    'tless;equals;equest;equiv;equivDD;eqvparsl;erDot;erarr;escr;esdot;esim;eta;etheth;eumleuml;euro;excl;exist;expectation;exp'// &
    'onentiale;fallingdotseq;fcy;female;ffilig;fflig;ffllig;ffr;filig;fjlig;flat;fllig;fltns;fnof;fopf;forall;fork;forkv;fparti'// &
    'nt;frac12frac12;frac13;frac14frac14;frac15;frac16;frac18;frac23;frac25;frac34frac34;frac35;frac38;frac45;frac56;frac58;fra'// &
    'c78;frasl;frown;fscr;gE;gEl;gacute;gamma;gammad;gap;gbreve;gcirc;gcy;gdot;ge;gel;geq;geqq;geqslant;ges;gescc;gesdot;gesdot'// &
    'o;gesdotol;gesl;gesles;gfr;gg;ggg;gimel;gjcy;gl;glE;gla;glj;gnE;gnap;gnapprox;gne;gneq;gneqq;gnsim;gopf;grave;gscr;gsim;gs'// &
    'ime;gsiml;gtgt;gtcc;gtcir;gtdot;gtlPar;gtquest;gtrapprox;gtrarr;gtrdot;gtreqless;gtreqqless;gtrless;gtrsim;gvertneqq;gvnE;'// &
    'hArr;hairsp;half;hamilt;hardcy;harr;harrcir;harrw;hbar;hcirc;hearts;heartsuit;hellip;hercon;hfr;hksearow;hkswarow;hoarr;ho'// &
    'mtht;hookleftarrow;hookrightarrow;hopf;horbar;hscr;hslash;hstrok;hybull;hyphen;iacuteiacute;ic;icircicirc;icy;iecy;iexclie'// &
    'xcl;iff;ifr;igraveigrave;ii;iiiint;iiint;iinfin;iiota;ijlig;imacr;image;imagline;imagpart;imath;imof;imped;in;incare;infin'// &
    ';infintie;inodot;int;intcal;integers;intercal;intlarhk;intprod;iocy;iogon;iopf;iota;iprod;iquestiquest;iscr;isin;isinE;isi'// &
    'ndot;isins;isinsv;isinv;it;itilde;iukcy;iumliuml;jcirc;jcy;jfr;jmath;jopf;jscr;jsercy;jukcy;kappa;kappav;kcedil;kcy;kfr;kg'// &
    'reen;khcy;kjcy;kopf;kscr;lAarr;lArr;lAtail;lBarr;lE;lEg;lHar;lacute;laemptyv;lagran;lambda;lang;langd;langle;lap;laquolaqu'// &
    'o;larr;larrb;larrbfs;larrfs;larrhk;larrlp;larrpl;larrsim;larrtl;lat;latail;late;lates;lbarr;lbbrk;lbrace;lbrack;lbrke;lbrk'// &
    'sld;lbrkslu;lcaron;lcedil;lceil;lcub;lcy;ldca;ldquo;ldquor;ldrdhar;ldrushar;ldsh;le;leftarrow;leftarrowtail;leftharpoondow'// &
    'n;leftharpoonup;leftleftarrows;leftrightarrow;leftrightarrows;leftrightharpoons;leftrightsquigarrow;leftthreetimes;leg;leq'// &
    ';leqq;leqslant;les;lescc;lesdot;lesdoto;lesdotor;lesg;lesges;lessapprox;lessdot;lesseqgtr;lesseqqgtr;lessgtr;lesssim;lfish'// &
    't;lfloor;lfr;lg;lgE;lhard;lharu;lharul;lhblk;ljcy;ll;llarr;llcorner;llhard;lltri;lmidot;lmoust;lmoustache;lnE;lnap;lnappro'// &
    'x;lne;lneq;lneqq;lnsim;loang;loarr;lobrk;longleftarrow;longleftrightarrow;longmapsto;longrightarrow;looparrowleft;looparro'// &
    'wright;lopar;lopf;loplus;lotimes;lowast;lowbar;loz;lozenge;lozf;lpar;lparlt;lrarr;lrcorner;lrhar;lrhard;lrm;lrtri;lsaquo;l'// &
    'scr;lsh;lsim;lsime;lsimg;lsqb;lsquo;lsquor;lstrok;ltlt;ltcc;ltcir;ltdot;lthree;ltimes;ltlarr;ltquest;ltrPar;ltri;ltrie;ltr'// &
    'if;lurdshar;luruhar;lvertneqq;lvnE;mDDot;macrmacr;male;malt;maltese;map;mapsto;mapstodown;mapstoleft;mapstoup;marker;mcomm'// &
    'a;mcy;mdash;measuredangle;mfr;mho;micromicro;mid;midast;midcir;middotmiddot;minus;minusb;minusd;minusdu;mlcp;mldr;mnplus;m'// &
    'odels;mopf;mp;mscr;mstpos;mu;multimap;mumap;nGg;nGt;nGtv;nLeftarrow;nLeftrightarrow;nLl;nLt;nLtv;nRightarrow;nVDash;nVdash'// &
    ';nabla;nacute;nang;nap;napE;napid;napos;napprox;natur;natural;naturals;nbspnbsp;nbump;nbumpe;ncap;ncaron;ncedil;ncong;ncon'// &
    'gdot;ncup;ncy;ndash;ne;neArr;nearhk;nearr;nearrow;nedot;nequiv;nesear;nesim;nexist;nexists;nfr;ngE;nge;ngeq;ngeqq;ngeqslan'// &
    't;nges;ngsim;ngt;ngtr;nhArr;nharr;nhpar;ni;nis;nisd;niv;njcy;nlArr;nlE;nlarr;nldr;nle;nleftarrow;nleftrightarrow;nleq;nleq'// &
    'q;nleqslant;nles;nless;nlsim;nlt;nltri;nltrie;nmid;nopf;notnot;notin;notinE;notindot;notinva;notinvb;notinvc;notni;notniva'// &
    ';notnivb;notnivc;npar;nparallel;nparsl;npart;npolint;npr;nprcue;npre;nprec;npreceq;nrArr;nrarr;nrarrc;nrarrw;nrightarrow;n'// &
    'rtri;nrtrie;nsc;nsccue;nsce;nscr;nshortmid;nshortparallel;nsim;nsime;nsimeq;nsmid;nspar;nsqsube;nsqsupe;nsub;nsubE;nsube;n'// &
    'subset;nsubseteq;nsubseteqq;nsucc;nsucceq;nsup;nsupE;nsupe;nsupset;nsupseteq;nsupseteqq;ntgl;ntildentilde;ntlg;ntrianglele'// &
    'ft;ntrianglelefteq;ntriangleright;ntrianglerighteq;nu;num;numero;numsp;nvDash;nvHarr;nvap;nvdash;nvge;nvgt;nvinfin;nvlArr;'// &
    'nvle;nvlt;nvltrie;nvrArr;nvrtrie;nvsim;nwArr;nwarhk;nwarr;nwarrow;nwnear;oS;oacuteoacute;oast;ocir;ocircocirc;ocy;odash;od'// &
    'blac;odiv;odot;odsold;oelig;ofcir;ofr;ogon;ograveograve;ogt;ohbar;ohm;oint;olarr;olcir;olcross;oline;olt;omacr;omega;omicr'// &
    'on;omid;ominus;oopf;opar;operp;oplus;or;orarr;ord;order;orderof;ordfordf;ordmordm;origof;oror;orslope;orv;oscr;oslashoslas'// &
    'h;osol;otildeotilde;otimes;otimesas;oumlouml;ovbar;par;parapara;parallel;parsim;parsl;part;pcy;percnt;period;permil;perp;p'// &
    'ertenk;pfr;phi;phiv;phmmat;phone;pi;pitchfork;piv;planck;planckh;plankv;plus;plusacir;plusb;pluscir;plusdo;plusdu;pluse;pl'// &
    'usmnplusmn;plussim;plustwo;pm;pointint;popf;poundpound;pr;prE;prap;prcue;pre;prec;precapprox;preccurlyeq;preceq;precnappro'// &
    'x;precneqq;precnsim;precsim;prime;primes;prnE;prnap;prnsim;prod;profalar;profline;profsurf;prop;propto;prsim;prurel;pscr;p'// &
    'si;puncsp;qfr;qint;qopf;qprime;qscr;quaternions;quatint;quest;questeq;quotquot;rAarr;rArr;rAtail;rBarr;rHar;race;racute;ra'// &
    'dic;raemptyv;rang;rangd;range;rangle;raquoraquo;rarr;rarrap;rarrb;rarrbfs;rarrc;rarrfs;rarrhk;rarrlp;rarrpl;rarrsim;rarrtl'// &
    ';rarrw;ratail;ratio;rationals;rbarr;rbbrk;rbrace;rbrack;rbrke;rbrksld;rbrkslu;rcaron;rcedil;rceil;rcub;rcy;rdca;rdldhar;rd'// &
    'quo;rdquor;rdsh;real;realine;realpart;reals;rect;regreg;rfisht;rfloor;rfr;rhard;rharu;rharul;rho;rhov;rightarrow;rightarro'// &
    'wtail;rightharpoondown;rightharpoonup;rightleftarrows;rightleftharpoons;rightrightarrows;rightsquigarrow;rightthreetimes;r'// &
    'ing;risingdotseq;rlarr;rlhar;rlm;rmoust;rmoustache;rnmid;roang;roarr;robrk;ropar;ropf;roplus;rotimes;rpar;rpargt;rppolint;'// &
    'rrarr;rsaquo;rscr;rsh;rsqb;rsquo;rsquor;rthree;rtimes;rtri;rtrie;rtrif;rtriltri;ruluhar;rx;sacute;sbquo;sc;scE;scap;scaron'// &
    ';sccue;sce;scedil;scirc;scnE;scnap;scnsim;scpolint;scsim;scy;sdot;sdotb;sdote;seArr;searhk;searr;searrow;sectsect;semi;ses'// &
    'war;setminus;setmn;sext;sfr;sfrown;sharp;shchcy;shcy;shortmid;shortparallel;shyshy;sigma;sigmaf;sigmav;sim;simdot;sime;sim'// &
    'eq;simg;simgE;siml;simlE;simne;simplus;simrarr;slarr;smallsetminus;smashp;smeparsl;smid;smile;smt;smte;smtes;softcy;sol;so'// &
    'lb;solbar;sopf;spades;spadesuit;spar;sqcap;sqcaps;sqcup;sqcups;sqsub;sqsube;sqsubset;sqsubseteq;sqsup;sqsupe;sqsupset;sqsu'// &
    'pseteq;squ;square;squarf;squf;srarr;sscr;ssetmn;ssmile;sstarf;star;starf;straightepsilon;straightphi;strns;sub;subE;subdot'// &
    ';sube;subedot;submult;subnE;subne;subplus;subrarr;subset;subseteq;subseteqq;subsetneq;subsetneqq;subsim;subsub;subsup;succ'// &
    ';succapprox;succcurlyeq;succeq;succnapprox;succneqq;succnsim;succsim;sum;sung;sup1sup1;sup2sup2;sup3sup3;sup;supE;supdot;s'// &
    'updsub;supe;supedot;suphsol;suphsub;suplarr;supmult;supnE;supne;supplus;supset;supseteq;supseteqq;supsetneq;supsetneqq;sup'// &
    'sim;supsub;supsup;swArr;swarhk;swarr;swarrow;swnwar;szligszlig;target;tau;tbrk;tcaron;tcedil;tcy;tdot;telrec;tfr;there4;th'// &
    'erefore;theta;thetasym;thetav;thickapprox;thicksim;thinsp;thkap;thksim;thornthorn;tilde;timestimes;timesb;timesbar;timesd;'// &
    'tint;toea;top;topbot;topcir;topf;topfork;tosa;tprime;trade;triangle;triangledown;triangleleft;trianglelefteq;triangleq;tri'// &
    'angleright;trianglerighteq;tridot;trie;triminus;triplus;trisb;tritime;trpezium;tscr;tscy;tshcy;tstrok;twixt;twoheadleftarr'// &
    'ow;twoheadrightarrow;uArr;uHar;uacuteuacute;uarr;ubrcy;ubreve;ucircucirc;ucy;udarr;udblac;udhar;ufisht;ufr;ugraveugrave;uh'// &
    'arl;uharr;uhblk;ulcorn;ulcorner;ulcrop;ultri;umacr;umluml;uogon;uopf;uparrow;updownarrow;upharpoonleft;upharpoonright;uplu'// &
    's;upsi;upsih;upsilon;upuparrows;urcorn;urcorner;urcrop;uring;urtri;uscr;utdot;utilde;utri;utrif;uuarr;uumluuml;uwangle;vAr'// &
    'r;vBar;vBarv;vDash;vangrt;varepsilon;varkappa;varnothing;varphi;varpi;varpropto;varr;varrho;varsigma;varsubsetneq;varsubse'// &
    'tneqq;varsupsetneq;varsupsetneqq;vartheta;vartriangleleft;vartriangleright;vcy;vdash;vee;veebar;veeeq;vellip;verbar;vert;v'// &
    'fr;vltri;vnsub;vnsup;vopf;vprop;vrtri;vscr;vsubnE;vsubne;vsupnE;vsupne;vzigzag;wcirc;wedbar;wedge;wedgeq;weierp;wfr;wopf;w'// &
    'p;wr;wreath;wscr;xcap;xcirc;xcup;xdtri;xfr;xhArr;xharr;xi;xlArr;xlarr;xmap;xnis;xodot;xopf;xoplus;xotime;xrArr;xrarr;xscr;'// &
    'xsqcup;xuplus;xutri;xvee;xwedge;yacuteyacute;yacy;ycirc;ycy;yenyen;yfr;yicy;yopf;yscr;yucy;yumlyuml;zacute;zcaron;zcy;zdot'// &
    ';zeetrf;zeta;zfr;zhcy;zigrarr;zopf;zscr;zwj;zwnj;'
  integer, parameter, public :: entity_starts(2232) = [ &
    1, 6, 12, 15, 19, 25, 32, 39, 44, 50, 54, 58, 64, 71, 77, 83, 87, 93, 98, 112, 117, 123, 128, 135, 141, 148, 152, 157, 167, &
    172, 179, 183, 191, 202, 207, 211, 216, 222, 227, 234, 239, 243, 248, 255, 259, 280, 288, 295, 301, 308, 314, 322, 327, &
    335, 345, 349, 353, 363, 375, 386, 398, 423, 445, 461, 467, 474, 484, 491, 507, 512, 522, 554, 560, 565, 569, 576, 579, &
    588, 593, 598, 603, 610, 615, 621, 628, 632, 636, 642, 646, 663, 678, 701, 718, 735, 743, 757, 762, 766, 773, 782, 804, &
    814, 830, 846, 867, 881, 901, 926, 947, 964, 979, 993, 1011, 1029, 1039, 1052, 1069, 1079, 1099, 1117, 1132, 1150, 1169, &
    1185, 1204, 1212, 1225, 1235, 1240, 1247, 1251, 1254, 1258, 1264, 1271, 1278, 1283, 1289, 1293, 1298, 1302, 1308, 1315, &
    1323, 1329, 1346, 1367, 1373, 1378, 1386, 1392, 1403, 1415, 1420, 1425, 1429, 1433, 1438, 1445, 1458, 1462, 1466, 1484, &
    1506, 1511, 1518, 1529, 1534, 1539, 1541, 1544, 1550, 1557, 1564, 1571, 1577, 1581, 1586, 1590, 1593, 1598, 1611, 1628, &
    1645, 1660, 1672, 1690, 1703, 1708, 1711, 1718, 1724, 1728, 1734, 1738, 1751, 1756, 1771, 1776, 1783, 1796, 1806, 1811, &
    1817, 1822, 1828, 1835, 1840, 1846, 1850, 1855, 1859, 1865, 1872, 1875, 1881, 1892, 1900, 1904, 1913, 1926, 1941, 1956, &
    1962, 1967, 1972, 1977, 1984, 1990, 1994, 1999, 2005, 2009, 2013, 2018, 2023, 2030, 2036, 2041, 2046, 2052, 2059, 2063, &
    2067, 2072, 2077, 2082, 2084, 2087, 2094, 2101, 2106, 2117, 2122, 2129, 2136, 2140, 2157, 2167, 2180, 2200, 2212, 2230, &
    2248, 2263, 2281, 2291, 2306, 2322, 2330, 2343, 2357, 2370, 2386, 2404, 2421, 2437, 2450, 2466, 2477, 2491, 2501, 2516, &
    2533, 2547, 2559, 2568, 2583, 2593, 2597, 2600, 2611, 2618, 2632, 2651, 2666, 2680, 2699, 2714, 2719, 2734, 2750, 2755, &
    2759, 2766, 2769, 2773, 2777, 2789, 2799, 2803, 2813, 2818, 2823, 2826, 2831, 2838, 2845, 2852, 2856, 2876, 2895, 2913, &
    2935, 2956, 2971, 2979, 2983, 2991, 3008, 3013, 3017, 3030, 3040, 3061, 3072, 3081, 3095, 3105, 3116, 3132, 3152, 3170, &
    3185, 3206, 3222, 3238, 3251, 3267, 3286, 3307, 3315, 3328, 3343, 3355, 3373, 3386, 3410, 3428, 3440, 3457, 3479, 3497, &
    3514, 3534, 3556, 3572, 3593, 3611, 3634, 3644, 3659, 3671, 3688, 3710, 3727, 3739, 3756, 3765, 3779, 3797, 3811, 3826, &
    3831, 3837, 3844, 3847, 3853, 3859, 3866, 3871, 3877, 3881, 3888, 3892, 3898, 3905, 3911, 3917, 3925, 3930, 3951, 3966, &
    3969, 3974, 3980, 3987, 3993, 4000, 4007, 4011, 4016, 4024, 4034, 4046, 4062, 4071, 4075, 4079, 4083, 4086, 4096, 4110, &
    4115, 4118, 4127, 4141, 4160, 4174, 4180, 4188, 4199, 4212, 4217, 4221, 4225, 4230, 4234, 4239, 4244, 4250, 4253, 4257, &
    4264, 4269, 4274, 4281, 4288, 4295, 4299, 4302, 4317, 4336, 4357, 4361, 4365, 4383, 4394, 4408, 4428, 4441, 4460, 4479, &
    4495, 4514, 4525, 4534, 4548, 4563, 4577, 4594, 4613, 4631, 4648, 4662, 4679, 4691, 4706, 4717, 4722, 4735, 4747, 4752, &
    4756, 4768, 4775, 4780, 4787, 4794, 4797, 4804, 4811, 4817, 4821, 4825, 4840, 4855, 4871, 4884, 4890, 4902, 4907, 4912, &
    4919, 4938, 4951, 4969, 4984, 5004, 5016, 5021, 5026, 5030, 5037, 5049, 5058, 5072, 5091, 5105, 5114, 5118, 5122, 5131, &
    5145, 5152, 5157, 5163, 5169, 5175, 5180, 5184, 5188, 5195, 5202, 5206, 5210, 5220, 5226, 5237, 5247, 5253, 5264, 5279, &
    5290, 5295, 5305, 5310, 5317, 5323, 5330, 5335, 5344, 5350, 5357, 5362, 5368, 5372, 5379, 5383, 5389, 5396, 5402, 5411, &
    5422, 5435, 5452, 5458, 5468, 5474, 5479, 5487, 5498, 5515, 5527, 5541, 5547, 5558, 5566, 5578, 5593, 5609, 5614, 5622, &
    5628, 5633, 5640, 5644, 5649, 5655, 5660, 5664, 5670, 5677, 5681, 5688, 5693, 5705, 5718, 5736, 5750, 5764, 5768, 5773, &
    5778, 5785, 5791, 5797, 5801, 5806, 5811, 5815, 5818, 5823, 5828, 5833, 5838, 5843, 5849, 5856, 5862, 5866, 5870, 5875, &
    5880, 5885, 5890, 5897, 5904, 5908, 5913, 5928, 5933, 5937, 5942, 5947, 5953, 5960, 5967, 5970, 5974, 5978, 5983, 5989, &
    5994, 6000, 6004, 6009, 6015, 6018, 6022, 6028, 6035, 6043, 6049, 6055, 6061, 6067, 6070, 6074, 6078, 6085, 6090, 6099, &
    6104, 6108, 6113, 6119, 6126, 6135, 6144, 6153, 6162, 6171, 6180, 6189, 6198, 6204, 6212, 6221, 6228, 6234, 6242, 6248, &
    6253, 6256, 6260, 6267, 6271, 6276, 6281, 6288, 6297, 6302, 6308, 6313, 6317, 6323, 6331, 6337, 6344, 6348, 6353, 6362, &
    6368, 6373, 6382, 6394, 6404, 6412, 6422, 6429, 6436, 6445, 6450, 6459, 6465, 6469, 6475, 6482, 6490, 6498, 6504, 6511, &
    6516, 6521, 6529, 6533, 6540, 6548, 6555, 6563, 6572, 6582, 6591, 6599, 6615, 6629, 6638, 6645, 6654, 6661, 6674, 6686, &
    6700, 6718, 6736, 6755, 6761, 6767, 6773, 6779, 6785, 6789, 6797, 6802, 6807, 6811, 6818, 6825, 6831, 6837, 6843, 6849, &
    6854, 6860, 6866, 6872, 6878, 6884, 6890, 6896, 6902, 6907, 6913, 6919, 6925, 6931, 6937, 6943, 6950, 6956, 6962, 6968, &
    6974, 6979, 6985, 6991, 6997, 7003, 7012, 7020, 7029, 7035, 7041, 7047, 7053, 7058, 7064, 7070, 7076, 7082, 7088, 7094, &
    7101, 7107, 7113, 7120, 7125, 7131, 7136, 7142, 7147, 7153, 7162, 7167, 7174, 7179, 7185, 7191, 7198, 7205, 7209, 7216, &
    7225, 7232, 7239, 7246, 7251, 7257, 7263, 7269, 7276, 7282, 7289, 7295, 7301, 7309, 7314, 7319, 7325, 7333, 7337, 7342, &
    7352, 7356, 7361, 7367, 7377, 7381, 7385, 7390, 7395, 7402, 7418, 7435, 7444, 7453, 7464, 7476, 7488, 7493, 7502, 7509, &
    7517, 7523, 7532, 7538, 7545, 7553, 7559, 7566, 7571, 7578, 7589, 7599, 7604, 7612, 7619, 7624, 7631, 7635, 7640, 7647, &
    7653, 7659, 7664, 7669, 7675, 7680, 7686, 7692, 7700, 7708, 7714, 7720, 7727, 7735, 7739, 7748, 7755, 7762, 7769, 7775, &
    7780, 7787, 7795, 7807, 7819, 7828, 7839, 7845, 7852, 7867, 7883, 7889, 7895, 7904, 7910, 7917, 7922, 7927, 7934, 7941, &
    7946, 7951, 7957, 7965, 7971, 7978, 7982, 7985, 7993, 7999, 8007, 8010, 8014, 8020, 8028, 8035, 8039, 8045, 8051, 8056, &
    8064, 8076, 8082, 8086, 8094, 8100, 8104, 8110, 8117, 8131, 8138, 8143, 8150, 8157, 8164, 8169, 8173, 8179, 8188, 8197, &
    8205, 8215, 8230, 8240, 8255, 8271, 8288, 8297, 8304, 8311, 8316, 8321, 8326, 8333, 8339, 8344, 8350, 8356, 8362, 8370, &
    8375, 8384, 8390, 8395, 8401, 8408, 8415, 8422, 8427, 8432, 8438, 8445, 8449, 8454, 8457, 8463, 8467, 8470, 8476, 8483, &
    8487, 8494, 8497, 8506, 8510, 8514, 8521, 8527, 8533, 8542, 8549, 8556, 8563, 8568, 8572, 8577, 8583, 8588, 8593, 8600, &
    8606, 8611, 8619, 8625, 8632, 8640, 8646, 8657, 8669, 8676, 8683, 8689, 8697, 8706, 8712, 8718, 8723, 8729, 8734, 8738, &
    8741, 8745, 8749, 8754, 8759, 8764, 8770, 8782, 8795, 8809, 8813, 8820, 8827, 8833, 8840, 8844, 8850, 8856, 8861, 8867, &
    8873, 8878, 8883, 8890, 8895, 8901, 8910, 8916, 8923, 8930, 8936, 8943, 8950, 8957, 8964, 8971, 8978, 8984, 8991, 8998, &
    9005, 9012, 9019, 9026, 9033, 9039, 9045, 9050, 9053, 9057, 9064, 9070, 9077, 9081, 9088, 9094, 9098, 9103, 9106, 9110, &
    9114, 9119, 9128, 9132, 9138, 9145, 9153, 9162, 9167, 9174, 9178, 9181, 9185, 9191, 9196, 9199, 9203, 9207, 9211, 9215, &
    9220, 9229, 9233, 9238, 9244, 9250, 9255, 9261, 9266, 9271, 9277, 9283, 9285, 9288, 9293, 9299, 9305, 9312, 9320, 9330, &
    9337, 9344, 9354, 9365, 9373, 9380, 9390, 9395, 9400, 9407, 9412, 9419, 9426, 9431, 9439, 9445, 9450, 9456, 9463, 9473, &
    9480, 9487, 9491, 9500, 9509, 9515, 9522, 9536, 9551, 9556, 9563, 9568, 9575, 9582, 9589, 9596, 9602, 9609, 9612, 9617, &
    9623, 9627, 9632, 9637, 9643, 9647, 9651, 9657, 9664, 9667, 9674, 9680, 9687, 9693, 9699, 9705, 9711, 9720, 9729, 9735, &
    9740, 9746, 9749, 9756, 9762, 9771, 9778, 9782, 9789, 9798, 9807, 9816, 9824, 9829, 9835, 9840, 9845, 9851, 9857, 9864, &
    9869, 9874, 9880, 9888, 9894, 9901, 9907, 9910, 9917, 9923, 9927, 9932, 9938, 9942, 9946, 9952, 9957, 9962, 9969, 9975, &
    9981, 9988, 9995, 9999, 10003, 10010, 10015, 10020, 10025, 10030, 10036, 10041, 10048, 10054, 10057, 10061, 10066, 10073, &
    10082, 10089, 10096, 10101, 10107, 10114, 10118, 10123, 10129, 10134, 10140, 10148, 10155, 10162, 10169, 10176, 10184, &
    10191, 10195, 10202, 10207, 10213, 10219, 10225, 10232, 10239, 10245, 10253, 10261, 10268, 10275, 10281, 10286, 10290, &
    10295, 10301, 10308, 10316, 10325, 10330, 10333, 10343, 10357, 10373, 10387, 10402, 10417, 10433, 10451, 10471, 10486, &
    10490, 10494, 10499, 10508, 10512, 10518, 10525, 10533, 10542, 10547, 10554, 10565, 10573, 10583, 10594, 10602, 10610, &
    10617, 10624, 10628, 10631, 10635, 10641, 10647, 10654, 10660, 10665, 10668, 10674, 10683, 10690, 10696, 10703, 10710, &
    10721, 10725, 10730, 10739, 10743, 10748, 10754, 10760, 10766, 10772, 10778, 10792, 10811, 10822, 10837, 10851, 10866, &
    10872, 10877, 10884, 10892, 10899, 10906, 10910, 10918, 10923, 10928, 10935, 10941, 10950, 10956, 10963, 10967, 10973, &
    10980, 10985, 10989, 10994, 11000, 11006, 11011, 11017, 11024, 11031, 11033, 11036, 11041, 11047, 11053, 11060, 11067, &
    11074, 11082, 11089, 11094, 11100, 11106, 11115, 11123, 11133, 11138, 11144, 11148, 11153, 11158, 11163, 11171, 11175, &
    11182, 11193, 11204, 11213, 11220, 11227, 11231, 11237, 11251, 11255, 11259, 11264, 11270, 11274, 11281, 11288, 11294, &
    11301, 11307, 11314, 11321, 11329, 11334, 11339, 11346, 11353, 11358, 11361, 11366, 11373, 11376, 11385, 11391, 11395, &
    11399, 11404, 11415, 11431, 11435, 11439, 11444, 11456, 11463, 11470, 11476, 11483, 11488, 11492, 11497, 11503, 11509, &
    11517, 11523, 11531, 11540, 11544, 11549, 11555, 11562, 11567, 11574, 11581, 11587, 11596, 11601, 11605, 11611, 11614, &
    11620, 11627, 11633, 11641, 11647, 11654, 11661, 11667, 11674, 11682, 11686, 11690, 11694, 11699, 11705, 11715, 11720, &
    11726, 11730, 11735, 11741, 11747, 11753, 11756, 11760, 11765, 11769, 11774, 11780, 11784, 11790, 11795, 11799, 11810, &
    11826, 11831, 11837, 11847, 11852, 11858, 11864, 11868, 11874, 11881, 11886, 11891, 11894, 11898, 11904, 11911, 11920, &
    11928, 11936, 11944, 11950, 11958, 11966, 11974, 11979, 11989, 11996, 12002, 12010, 12014, 12021, 12026, 12032, 12040, &
    12046, 12052, 12059, 12066, 12078, 12084, 12091, 12095, 12102, 12107, 12112, 12122, 12137, 12142, 12148, 12155, 12161, &
    12167, 12175, 12183, 12188, 12194, 12200, 12208, 12218, 12229, 12235, 12243, 12248, 12254, 12260, 12268, 12278, 12289, &
    12294, 12300, 12307, 12312, 12326, 12342, 12357, 12374, 12377, 12381, 12388, 12394, 12401, 12408, 12413, 12420, 12425, &
    12430, 12438, 12445, 12450, 12455, 12463, 12470, 12478, 12484, 12490, 12497, 12503, 12511, 12518, 12521, 12527, 12534, &
    12539, 12544, 12549, 12555, 12559, 12565, 12572, 12577, 12582, 12589, 12595, 12601, 12605, 12610, 12616, 12623, 12627, &
    12633, 12637, 12642, 12648, 12654, 12662, 12668, 12672, 12678, 12684, 12692, 12697, 12704, 12709, 12714, 12720, 12726, &
    12729, 12735, 12739, 12745, 12753, 12757, 12762, 12766, 12771, 12778, 12783, 12791, 12795, 12800, 12806, 12813, 12818, &
    12824, 12831, 12838, 12847, 12851, 12856, 12862, 12866, 12870, 12875, 12884, 12891, 12897, 12902, 12906, 12913, 12920, &
    12927, 12932, 12940, 12944, 12948, 12953, 12960, 12966, 12969, 12979, 12983, 12990, 12998, 13005, 13010, 13019, 13025, &
    13033, 13040, 13047, 13053, 13059, 13066, 13074, 13082, 13085, 13094, 13099, 13104, 13110, 13113, 13117, 13122, 13128, &
    13132, 13137, 13148, 13160, 13167, 13179, 13188, 13197, 13205, 13211, 13218, 13223, 13229, 13236, 13241, 13250, 13259, &
    13268, 13273, 13280, 13286, 13293, 13298, 13302, 13309, 13313, 13318, 13323, 13330, 13335, 13347, 13355, 13361, 13369, &
    13373, 13378, 13384, 13389, 13396, 13402, 13407, 13412, 13419, 13425, 13434, 13439, 13445, 13451, 13458, 13463, 13469, &
    13474, 13481, 13487, 13495, 13501, 13508, 13515, 13522, 13529, 13537, 13544, 13550, 13557, 13563, 13573, 13579, 13585, &
    13592, 13599, 13605, 13613, 13621, 13628, 13635, 13641, 13646, 13650, 13655, 13663, 13669, 13676, 13681, 13686, 13694, &
    13703, 13709, 13714, 13717, 13721, 13728, 13735, 13739, 13745, 13751, 13758, 13762, 13767, 13778, 13793, 13810, 13825, &
    13841, 13859, 13876, 13892, 13908, 13913, 13926, 13932, 13938, 13942, 13949, 13960, 13966, 13972, 13978, 13984, 13990, &
    13995, 14002, 14010, 14015, 14022, 14031, 14037, 14044, 14049, 14053, 14058, 14064, 14071, 14078, 14085, 14090, 14096, &
    14102, 14111, 14119, 14122, 14129, 14135, 14138, 14142, 14147, 14154, 14160, 14164, 14171, 14177, 14182, 14188, 14195, &
    14204, 14210, 14214, 14219, 14225, 14231, 14237, 14244, 14250, 14258, 14262, 14267, 14272, 14279, 14288, 14294, 14299, &
    14303, 14310, 14316, 14323, 14328, 14337, 14351, 14354, 14358, 14364, 14371, 14378, 14382, 14389, 14394, 14400, 14405, &
    14411, 14416, 14422, 14428, 14436, 14444, 14450, 14464, 14471, 14480, 14485, 14491, 14495, 14500, 14506, 14513, 14517, &
    14522, 14529, 14534, 14541, 14551, 14556, 14562, 14569, 14575, 14582, 14588, 14595, 14604, 14615, 14621, 14628, 14637, &
    14648, 14652, 14659, 14666, 14671, 14677, 14682, 14689, 14696, 14703, 14708, 14714, 14730, 14742, 14748, 14752, 14757, &
    14764, 14769, 14777, 14785, 14791, 14797, 14805, 14813, 14820, 14829, 14839, 14849, 14860, 14867, 14874, 14881, 14886, &
    14897, 14909, 14916, 14928, 14937, 14946, 14954, 14958, 14963, 14967, 14972, 14976, 14981, 14985, 14990, 14994, 14999, &
    15006, 15014, 15019, 15027, 15035, 15043, 15051, 15059, 15065, 15071, 15079, 15086, 15095, 15105, 15115, 15126, 15133, &
    15140, 15147, 15153, 15160, 15166, 15174, 15181, 15186, 15192, 15199, 15203, 15208, 15215, 15222, 15226, 15231, 15238, &
    15242, 15249, 15259, 15265, 15274, 15281, 15293, 15302, 15309, 15315, 15322, 15327, 15333, 15339, 15344, 15350, 15357, &
    15366, 15373, 15378, 15383, 15387, 15394, 15401, 15406, 15414, 15419, 15426, 15432, 15441, 15454, 15467, 15482, 15492, &
    15506, 15522, 15529, 15534, 15543, 15551, 15557, 15565, 15574, 15579, 15584, 15590, 15597, 15603, 15620, 15638, 15643, &
    15648, 15654, 15661, 15666, 15672, 15679, 15684, 15690, 15694, 15700, 15707, 15713, 15720, 15724, 15730, 15737, 15743, &
    15749, 15755, 15762, 15771, 15778, 15784, 15790, 15793, 15797, 15803, 15808, 15816, 15828, 15842, 15857, 15863, 15868, &
    15874, 15882, 15893, 15900, 15909, 15916, 15922, 15928, 15933, 15939, 15946, 15951, 15957, 15963, 15967, 15972, 15980, &
    15985, 15990, 15996, 16002, 16009, 16020, 16029, 16040, 16047, 16053, 16063, 16068, 16075, 16084, 16097, 16111, 16124, &
    16138, 16147, 16163, 16180, 16184, 16190, 16194, 16201, 16207, 16214, 16221, 16226, 16230, 16236, 16242, 16248, 16253, &
    16259, 16265, 16270, 16277, 16284, 16291, 16298, 16306, 16312, 16319, 16325, 16332, 16339, 16343, 16348, 16351, 16354, &
    16361, 16366, 16371, 16377, 16382, 16388, 16392, 16398, 16404, 16407, 16413, 16419, 16424, 16429, 16435, 16440, 16447, &
    16454, 16460, 16466, 16471, 16478, 16485, 16491, 16496, 16503, 16509, 16516, 16521, 16527, 16531, 16534, 16538, 16542, &
    16547, 16552, 16557, 16562, 16566, 16571, 16578, 16585, 16589, 16594, 16601, 16606, 16610, 16615, 16623, 16628, 16633, &
    16637, 16642]
  integer, parameter, public :: entity_codes(2231) = [ &
    198, 198, 38, 38, 193, 193, 258, 194, 194, 1040, 120068, 192, 192, 913, 256, 10835, 260, 120120, 8289, 197, 197, 119964, &
    8788, 195, 195, 196, 196, 8726, 10983, 8966, 1041, 8757, 8492, 914, 120069, 120121, 728, 8492, 8782, 1063, 169, 169, 262, &
    8914, 8517, 8493, 268, 199, 199, 264, 8752, 266, 184, 183, 8493, 935, 8857, 8854, 8853, 8855, 8754, 8221, 8217, 8759, &
    10868, 8801, 8751, 8750, 8450, 8720, 8755, 10799, 119966, 8915, 8781, 8517, 10513, 1026, 1029, 1039, 8225, 8609, 10980, &
    270, 1044, 8711, 916, 120071, 180, 729, 733, 96, 732, 8900, 8518, 120123, 168, 8412, 8784, 8751, 168, 8659, 8656, 8660, &
    10980, 10232, 10234, 10233, 8658, 8872, 8657, 8661, 8741, 8595, 10515, 8693, 785, 10576, 10590, 8637, 10582, 10591, 8641, &
    10583, 8868, 8615, 8659, 119967, 272, 330, 208, 208, 201, 201, 282, 202, 202, 1069, 278, 120072, 200, 200, 8712, 274, 9723, &
    9643, 280, 120124, 917, 10869, 8770, 8652, 8496, 10867, 919, 203, 203, 8707, 8519, 1060, 120073, 9724, 9642, 120125, 8704, &
    8497, 8497, 1027, 62, 62, 915, 988, 286, 290, 284, 1043, 288, 120074, 8921, 120126, 8805, 8923, 8807, 10914, 8823, 10878, &
    8819, 119970, 8811, 1066, 711, 94, 292, 8460, 8459, 8461, 9472, 8459, 294, 8782, 8783, 1045, 306, 1025, 205, 205, 206, 206, &
    1048, 304, 8465, 204, 204, 8465, 298, 8520, 8658, 8748, 8747, 8898, 8291, 8290, 302, 120128, 921, 8464, 296, 1030, 207, &
    207, 308, 1049, 120077, 120129, 119973, 1032, 1028, 1061, 1036, 922, 310, 1050, 120078, 120130, 119974, 1033, 60, 60, 313, &
    923, 10218, 8466, 8606, 317, 315, 1051, 10216, 8592, 8676, 8646, 8968, 10214, 10593, 8643, 10585, 8970, 8596, 10574, 8867, &
    8612, 10586, 8882, 10703, 8884, 10577, 10592, 8639, 10584, 8636, 10578, 8656, 8660, 8922, 8806, 8822, 10913, 10877, 8818, &
    120079, 8920, 8666, 319, 10229, 10231, 10230, 10232, 10234, 10233, 120131, 8601, 8600, 8466, 8624, 321, 8810, 10501, 1052, &
    8287, 8499, 120080, 8723, 120132, 8499, 924, 1034, 323, 327, 325, 1053, 8203, 8203, 8203, 8203, 8811, 8810, 10, 120081, &
    8288, 160, 8469, 10988, 8802, 8813, 8742, 8713, 8800, 8770, 8708, 8815, 8817, 8807, 8811, 8825, 10878, 8821, 8782, 8783, &
    8938, 10703, 8940, 8814, 8816, 8824, 8810, 10877, 8820, 10914, 10913, 8832, 10927, 8928, 8716, 8939, 10704, 8941, 8847, &
    8930, 8848, 8931, 8834, 8840, 8833, 10928, 8929, 8831, 8835, 8841, 8769, 8772, 8775, 8777, 8740, 119977, 209, 209, 925, &
    338, 211, 211, 212, 212, 1054, 336, 120082, 210, 210, 332, 937, 927, 120134, 8220, 8216, 10836, 119978, 216, 216, 213, 213, &
    10807, 214, 214, 8254, 9182, 9140, 9180, 8706, 1055, 120083, 934, 928, 177, 8460, 8473, 10939, 8826, 10927, 8828, 8830, &
    8243, 8719, 8759, 8733, 119979, 936, 34, 34, 120084, 8474, 119980, 10512, 174, 174, 340, 10219, 8608, 10518, 344, 342, &
    1056, 8476, 8715, 8651, 10607, 8476, 929, 10217, 8594, 8677, 8644, 8969, 10215, 10589, 8642, 10581, 8971, 8866, 8614, &
    10587, 8883, 10704, 8885, 10575, 10588, 8638, 10580, 8640, 10579, 8658, 8477, 10608, 8667, 8475, 8625, 10740, 1065, 1064, &
    1068, 346, 10940, 352, 350, 348, 1057, 120086, 8595, 8592, 8594, 8593, 931, 8728, 120138, 8730, 9633, 8851, 8847, 8849, &
    8848, 8850, 8852, 119982, 8902, 8912, 8912, 8838, 8827, 10928, 8829, 8831, 8715, 8721, 8913, 8835, 8839, 8913, 222, 222, &
    8482, 1035, 1062, 9, 932, 356, 354, 1058, 120087, 8756, 920, 8287, 8201, 8764, 8771, 8773, 8776, 120139, 8411, 119983, 358, &
    218, 218, 8607, 10569, 1038, 364, 219, 219, 1059, 368, 120088, 217, 217, 362, 95, 9183, 9141, 9181, 8899, 8846, 370, &
    120140, 8593, 10514, 8645, 8597, 10606, 8869, 8613, 8657, 8661, 8598, 8599, 978, 933, 366, 119984, 360, 220, 220, 8875, &
    10987, 1042, 8873, 10982, 8897, 8214, 8214, 8739, 124, 10072, 8768, 8202, 120089, 120141, 119985, 8874, 372, 8896, 120090, &
    120142, 119986, 120091, 926, 120143, 119987, 1071, 1031, 1070, 221, 221, 374, 1067, 120092, 120144, 119988, 376, 1046, 377, &
    381, 1047, 379, 8203, 918, 8488, 8484, 119989, 225, 225, 259, 8766, 8766, 8767, 226, 226, 180, 180, 1072, 230, 230, 8289, &
    120094, 224, 224, 8501, 8501, 945, 257, 10815, 38, 38, 8743, 10837, 10844, 10840, 10842, 8736, 10660, 8736, 8737, 10664, &
    10665, 10666, 10667, 10668, 10669, 10670, 10671, 8735, 8894, 10653, 8738, 197, 9084, 261, 120146, 8776, 10864, 10863, 8778, &
    8779, 39, 8776, 8778, 229, 229, 119990, 42, 8776, 8781, 227, 227, 228, 228, 8755, 10769, 10989, 8780, 1014, 8245, 8765, &
    8909, 8893, 8965, 8965, 9141, 9142, 8780, 1073, 8222, 8757, 8757, 10672, 1014, 8492, 946, 8502, 8812, 120095, 8898, 9711, &
    8899, 10752, 10753, 10754, 10758, 9733, 9661, 9651, 10756, 8897, 8896, 10509, 10731, 9642, 9652, 9662, 9666, 9656, 9251, &
    9618, 9617, 9619, 9608, 61, 8801, 8976, 120147, 8869, 8869, 8904, 9559, 9556, 9558, 9555, 9552, 9574, 9577, 9572, 9575, &
    9565, 9562, 9564, 9561, 9553, 9580, 9571, 9568, 9579, 9570, 9567, 10697, 9557, 9554, 9488, 9484, 9472, 9573, 9576, 9516, &
    9524, 8863, 8862, 8864, 9563, 9560, 9496, 9492, 9474, 9578, 9569, 9566, 9532, 9508, 9500, 8245, 728, 166, 166, 119991, &
    8271, 8765, 8909, 92, 10693, 10184, 8226, 8226, 8782, 10926, 8783, 8783, 263, 8745, 10820, 10825, 10827, 10823, 10816, &
    8745, 8257, 711, 10829, 269, 231, 231, 265, 10828, 10832, 267, 184, 184, 10674, 162, 162, 183, 120096, 1095, 10003, 10003, &
    967, 9675, 10691, 710, 8791, 8634, 8635, 174, 9416, 8859, 8858, 8861, 8791, 10768, 10991, 10690, 9827, 9827, 58, 8788, &
    8788, 44, 64, 8705, 8728, 8705, 8450, 8773, 10861, 8750, 120148, 8720, 169, 169, 8471, 8629, 10007, 119992, 10959, 10961, &
    10960, 10962, 8943, 10552, 10549, 8926, 8927, 8630, 10557, 8746, 10824, 10822, 10826, 8845, 10821, 8746, 8631, 10556, 8926, &
    8927, 8910, 8911, 164, 164, 8630, 8631, 8910, 8911, 8754, 8753, 9005, 8659, 10597, 8224, 8504, 8595, 8208, 8867, 10511, &
    733, 271, 1076, 8518, 8225, 8650, 10871, 176, 176, 948, 10673, 10623, 120097, 8643, 8642, 8900, 8900, 9830, 9830, 168, 989, &
    8946, 247, 247, 247, 8903, 8903, 1106, 8990, 8973, 36, 120149, 729, 8784, 8785, 8760, 8724, 8865, 8966, 8595, 8650, 8643, &
    8642, 10512, 8991, 8972, 119993, 1109, 10742, 273, 8945, 9663, 9662, 8693, 10607, 10662, 1119, 10239, 10871, 8785, 233, &
    233, 10862, 283, 8790, 234, 234, 8789, 1101, 279, 8519, 8786, 120098, 10906, 232, 232, 10902, 10904, 10905, 9191, 8467, &
    10901, 10903, 275, 8709, 8709, 8709, 8196, 8197, 8195, 331, 8194, 281, 120150, 8917, 10723, 10865, 949, 949, 1013, 8790, &
    8789, 8770, 10902, 10901, 61, 8799, 8801, 10872, 10725, 8787, 10609, 8495, 8784, 8770, 951, 240, 240, 235, 235, 8364, 33, &
    8707, 8496, 8519, 8786, 1092, 9792, 64259, 64256, 64260, 120099, 64257, 102, 9837, 64258, 9649, 402, 120151, 8704, 8916, &
    10969, 10765, 189, 189, 8531, 188, 188, 8533, 8537, 8539, 8532, 8534, 190, 190, 8535, 8540, 8536, 8538, 8541, 8542, 8260, &
    8994, 119995, 8807, 10892, 501, 947, 989, 10886, 287, 285, 1075, 289, 8805, 8923, 8805, 8807, 10878, 10878, 10921, 10880, &
    10882, 10884, 8923, 10900, 120100, 8811, 8921, 8503, 1107, 8823, 10898, 10917, 10916, 8809, 10890, 10890, 10888, 10888, &
    8809, 8935, 120152, 96, 8458, 8819, 10894, 10896, 62, 62, 10919, 10874, 8919, 10645, 10876, 10886, 10616, 8919, 8923, &
    10892, 8823, 8819, 8809, 8809, 8660, 8202, 189, 8459, 1098, 8596, 10568, 8621, 8463, 293, 9829, 9829, 8230, 8889, 120101, &
    10533, 10534, 8703, 8763, 8617, 8618, 120153, 8213, 119997, 8463, 295, 8259, 8208, 237, 237, 8291, 238, 238, 1080, 1077, &
    161, 161, 8660, 120102, 236, 236, 8520, 10764, 8749, 10716, 8489, 307, 299, 8465, 8464, 8465, 305, 8887, 437, 8712, 8453, &
    8734, 10717, 305, 8747, 8890, 8484, 8890, 10775, 10812, 1105, 303, 120154, 953, 10812, 191, 191, 119998, 8712, 8953, 8949, &
    8948, 8947, 8712, 8290, 297, 1110, 239, 239, 309, 1081, 120103, 567, 120155, 119999, 1112, 1108, 954, 1008, 311, 1082, &
    120104, 312, 1093, 1116, 120156, 120000, 8666, 8656, 10523, 10510, 8806, 10891, 10594, 314, 10676, 8466, 955, 10216, 10641, &
    10216, 10885, 171, 171, 8592, 8676, 10527, 10525, 8617, 8619, 10553, 10611, 8610, 10923, 10521, 10925, 10925, 10508, 10098, &
    123, 91, 10635, 10639, 10637, 318, 316, 8968, 123, 1083, 10550, 8220, 8222, 10599, 10571, 8626, 8804, 8592, 8610, 8637, &
    8636, 8647, 8596, 8646, 8651, 8621, 8907, 8922, 8804, 8806, 10877, 10877, 10920, 10879, 10881, 10883, 8922, 10899, 10885, &
    8918, 8922, 10891, 8822, 8818, 10620, 8970, 120105, 8822, 10897, 8637, 8636, 10602, 9604, 1113, 8810, 8647, 8990, 10603, &
    9722, 320, 9136, 9136, 8808, 10889, 10889, 10887, 10887, 8808, 8934, 10220, 8701, 10214, 10229, 10231, 10236, 10230, 8619, &
    8620, 10629, 120157, 10797, 10804, 8727, 95, 9674, 9674, 10731, 40, 10643, 8646, 8991, 8651, 10605, 8206, 8895, 8249, &
    120001, 8624, 8818, 10893, 10895, 91, 8216, 8218, 322, 60, 60, 10918, 10873, 8918, 8907, 8905, 10614, 10875, 10646, 9667, &
    8884, 9666, 10570, 10598, 8808, 8808, 8762, 175, 175, 9794, 10016, 10016, 8614, 8614, 8615, 8612, 8613, 9646, 10793, 1084, &
    8212, 8737, 120106, 8487, 181, 181, 8739, 42, 10992, 183, 183, 8722, 8863, 8760, 10794, 10971, 8230, 8723, 8871, 120158, &
    8723, 120002, 8766, 956, 8888, 8888, 8921, 8811, 8811, 8653, 8654, 8920, 8810, 8810, 8655, 8879, 8878, 8711, 324, 8736, &
    8777, 10864, 8779, 329, 8777, 9838, 9838, 8469, 160, 160, 8782, 8783, 10819, 328, 326, 8775, 10861, 10818, 1085, 8211, &
    8800, 8663, 10532, 8599, 8599, 8784, 8802, 10536, 8770, 8708, 8708, 120107, 8807, 8817, 8817, 8807, 10878, 10878, 8821, &
    8815, 8815, 8654, 8622, 10994, 8715, 8956, 8954, 8715, 1114, 8653, 8806, 8602, 8229, 8816, 8602, 8622, 8816, 8806, 10877, &
    10877, 8814, 8820, 8814, 8938, 8940, 8740, 120159, 172, 172, 8713, 8953, 8949, 8713, 8951, 8950, 8716, 8716, 8958, 8957, &
    8742, 8742, 11005, 8706, 10772, 8832, 8928, 10927, 8832, 10927, 8655, 8603, 10547, 8605, 8603, 8939, 8941, 8833, 8929, &
    10928, 120003, 8740, 8742, 8769, 8772, 8772, 8740, 8742, 8930, 8931, 8836, 10949, 8840, 8834, 8840, 10949, 8833, 10928, &
    8837, 10950, 8841, 8835, 8841, 10950, 8825, 241, 241, 8824, 8938, 8940, 8939, 8941, 957, 35, 8470, 8199, 8877, 10500, 8781, &
    8876, 8805, 62, 10718, 10498, 8804, 60, 8884, 10499, 8885, 8764, 8662, 10531, 8598, 8598, 10535, 9416, 243, 243, 8859, &
    8858, 244, 244, 1086, 8861, 337, 10808, 8857, 10684, 339, 10687, 120108, 731, 242, 242, 10689, 10677, 937, 8750, 8634, &
    10686, 10683, 8254, 10688, 333, 969, 959, 10678, 8854, 120160, 10679, 10681, 8853, 8744, 8635, 10845, 8500, 8500, 170, 170, &
    186, 186, 8886, 10838, 10839, 10843, 8500, 248, 248, 8856, 245, 245, 8855, 10806, 246, 246, 9021, 8741, 182, 182, 8741, &
    10995, 11005, 8706, 1087, 37, 46, 8240, 8869, 8241, 120109, 966, 981, 8499, 9742, 960, 8916, 982, 8463, 8462, 8463, 43, &
    10787, 8862, 10786, 8724, 10789, 10866, 177, 177, 10790, 10791, 177, 10773, 120161, 163, 163, 8826, 10931, 10935, 8828, &
    10927, 8826, 10935, 8828, 10927, 10937, 10933, 8936, 8830, 8242, 8473, 10933, 10937, 8936, 8719, 9006, 8978, 8979, 8733, &
    8733, 8830, 8880, 120005, 968, 8200, 120110, 10764, 120162, 8279, 120006, 8461, 10774, 63, 8799, 34, 34, 8667, 8658, 10524, &
    10511, 10596, 8765, 341, 8730, 10675, 10217, 10642, 10661, 10217, 187, 187, 8594, 10613, 8677, 10528, 10547, 10526, 8618, &
    8620, 10565, 10612, 8611, 8605, 10522, 8758, 8474, 10509, 10099, 125, 93, 10636, 10638, 10640, 345, 343, 8969, 125, 1088, &
    10551, 10601, 8221, 8221, 8627, 8476, 8475, 8476, 8477, 9645, 174, 174, 10621, 8971, 120111, 8641, 8640, 10604, 961, 1009, &
    8594, 8611, 8641, 8640, 8644, 8652, 8649, 8605, 8908, 730, 8787, 8644, 8652, 8207, 9137, 9137, 10990, 10221, 8702, 10215, &
    10630, 120163, 10798, 10805, 41, 10644, 10770, 8649, 8250, 120007, 8625, 93, 8217, 8217, 8908, 8906, 9657, 8885, 9656, &
    10702, 10600, 8478, 347, 8218, 8827, 10932, 10936, 353, 8829, 10928, 351, 349, 10934, 10938, 8937, 10771, 8831, 1089, 8901, &
    8865, 10854, 8664, 10533, 8600, 8600, 167, 167, 59, 10537, 8726, 8726, 10038, 120112, 8994, 9839, 1097, 1096, 8739, 8741, &
    173, 173, 963, 962, 962, 8764, 10858, 8771, 8771, 10910, 10912, 10909, 10911, 8774, 10788, 10610, 8592, 8726, 10803, 10724, &
    8739, 8995, 10922, 10924, 10924, 1100, 47, 10692, 9023, 120164, 9824, 9824, 8741, 8851, 8851, 8852, 8852, 8847, 8849, 8847, &
    8849, 8848, 8850, 8848, 8850, 9633, 9633, 9642, 9642, 8594, 120008, 8726, 8995, 8902, 9734, 9733, 1013, 981, 175, 8834, &
    10949, 10941, 8838, 10947, 10945, 10955, 8842, 10943, 10617, 8834, 8838, 10949, 8842, 10955, 10951, 10965, 10963, 8827, &
    10936, 8829, 10928, 10938, 10934, 8937, 8831, 8721, 9834, 185, 185, 178, 178, 179, 179, 8835, 10950, 10942, 10968, 8839, &
    10948, 10185, 10967, 10619, 10946, 10956, 8843, 10944, 8835, 8839, 10950, 8843, 10956, 10952, 10964, 10966, 8665, 10534, &
    8601, 8601, 10538, 223, 223, 8982, 964, 9140, 357, 355, 1090, 8411, 8981, 120113, 8756, 8756, 952, 977, 977, 8776, 8764, &
    8201, 8776, 8764, 254, 254, 732, 215, 215, 8864, 10801, 10800, 8749, 10536, 8868, 9014, 10993, 120165, 10970, 10537, 8244, &
    8482, 9653, 9663, 9667, 8884, 8796, 9657, 8885, 9708, 8796, 10810, 10809, 10701, 10811, 9186, 120009, 1094, 1115, 359, &
    8812, 8606, 8608, 8657, 10595, 250, 250, 8593, 1118, 365, 251, 251, 1091, 8645, 369, 10606, 10622, 120114, 249, 249, 8639, &
    8638, 9600, 8988, 8988, 8975, 9720, 363, 168, 168, 371, 120166, 8593, 8597, 8639, 8638, 8846, 965, 978, 965, 8648, 8989, &
    8989, 8974, 367, 9721, 120010, 8944, 361, 9653, 9652, 8648, 252, 252, 10663, 8661, 10984, 10985, 8872, 10652, 1013, 1008, &
    8709, 981, 982, 8733, 8597, 1009, 962, 8842, 10955, 8843, 10956, 977, 8882, 8883, 1074, 8866, 8744, 8891, 8794, 8942, 124, &
    124, 120115, 8882, 8834, 8835, 120167, 8733, 8883, 120011, 10955, 8842, 10956, 8843, 10650, 373, 10847, 8743, 8793, 8472, &
    120116, 120168, 8472, 8768, 8768, 120012, 8898, 9711, 8899, 9661, 120117, 10234, 10231, 958, 10232, 10229, 10236, 8955, &
    10752, 120169, 10753, 10754, 10233, 10230, 120013, 10758, 10756, 9651, 8897, 8896, 253, 253, 1103, 375, 1099, 165, 165, &
    120118, 1111, 120170, 120014, 1102, 255, 255, 378, 382, 1079, 380, 8488, 950, 120119, 1078, 8669, 120171, 120015, 8205, 8204]
  integer, parameter, public :: entities_with_two(93) = [ &
    337, 341, 342, 344, 346, 347, 349, 354, 355, 357, 358, 360, 364, 366, 368, 370, 373, 375, 376, 538, 639, 752, 753, 827, &
    903, 1060, 1111, 1149, 1150, 1282, 1321, 1405, 1406, 1447, 1448, 1449, 1452, 1453, 1454, 1460, 1462, 1463, 1471, 1472, &
    1477, 1486, 1489, 1493, 1496, 1497, 1498, 1511, 1518, 1519, 1520, 1531, 1532, 1542, 1543, 1547, 1549, 1552, 1553, 1559, &
    1571, 1573, 1575, 1577, 1579, 1581, 1583, 1598, 1600, 1601, 1604, 1605, 1606, 1608, 1609, 1761, 1921, 1931, 1933, 2142, &
    2143, 2144, 2145, 2159, 2160, 2165, 2166, 2167, 2168]
  integer, parameter, public :: second_codes(93) = [ &
    824, 824, 824, 824, 824, 824, 824, 824, 824, 824, 824, 824, 824, 824, 824, 8402, 824, 824, 8402, 8202, 819, 8421, 8421, &
    65024, 65024, 106, 65024, 65024, 65024, 65024, 65024, 65024, 65024, 824, 8402, 824, 824, 8402, 824, 8402, 824, 824, 824, &
    824, 824, 824, 824, 824, 824, 824, 824, 824, 824, 824, 824, 824, 824, 8421, 824, 824, 824, 824, 824, 824, 824, 8402, 824, &
    824, 824, 8402, 824, 8402, 8402, 8402, 8402, 8402, 8402, 8402, 8402, 817, 65024, 65024, 65024, 65024, 65024, 65024, 65024, &
    8402, 8402, 65024, 65024, 65024, 65024]
  integer, parameter, public :: last_of_letter(59) = [ &
    0, 27, 39, 75, 129, 159, 167, 189, 201, 230, 237, 245, 305, 314, 386, 415, 434, 439, 484, 524, 547, 587, 604, 609, 613, &
    624, 634, 634, 634, 634, 634, 634, 634, 703, 819, 918, 984, 1051, 1090, 1150, 1178, 1234, 1242, 1252, 1406, 1446, 1614, &
    1675, 1744, 1755, 1859, 2017, 2075, 2127, 2169, 2180, 2204, 2218, 2231]
end module html_entity_table
