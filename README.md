# forthtml

HTML and URLs as browsers read them, in Fortran: from the bytes of a page to a tree of elements and texts, however broken the page is, and from the
address in a link to the one it means.

It follows the standards of the WHATWG for [HTML](https://html.spec.whatwg.org/multipage/parsing.html) and [URLs](https://url.spec.whatwg.org) and passes the published tests of
[html5lib](https://github.com/html5lib/html5lib-tests) for tokens and character sets and those of the
[web platform](https://github.com/web-platform-tests/wpt) for trees, URLs and the character sets of East Asia. Not covered are pages that change while they are read (`document.write`) and the new
element `selectedcontent`.

```fortran
use forthtml
type(html_tree) :: tree
character(len=:), allocatable :: text
integer :: length, node
logical :: is_known

call decode_text(bytes, choose_charset(bytes, 'text/html; charset=utf-8'), text, length, is_known)
call parse_html(text(1:length), tree)
node = 1                                  ! the document
do while (node > 0)
  if (tree%nodes(node)%kind == text_node) print *, tree%text(tree%nodes(node)%first:tree%nodes(node)%last)
  node = next_node(tree, node, 1)
end do
```

| Procedure | |
|---|---|
| `choose_charset(bytes, header)` | the character set that the header, a mark at the beginning or the page itself names |
| `decode_text(bytes, charset, text, length, is_known)` | UTF-8 from all character sets that browsers read, with GBK, gb18030, Big5, EUC-JP, ISO-2022-JP, Shift_JIS and EUC-KR. `is_known` is false for `replacement`, which stands for sets that they refuse |
| `parse_html(page, tree)` | the tree of a page |
| `parse_part(page, name, space, tree)` | the tree of what could stand in the element `name` |
| `find_attribute`, `has_attribute`, `node_name`, `next_node`, `node_after` | reading of the tree |

```fortran
use web_urls
type(web_url) :: base, url

call read_url('http://example.org/a/b?c', base, is_right)
call read_url('../d?ä', url, is_right, base)         ! url%text(1:url%length) is http://example.org/d?%C3%A4
print *, url%text(url%path(1):url%path(2))           ! also scheme, user, password, host, port, query and fragment
```

Names of hosts with other letters become `xn--...`, and IPv4 and IPv6 addresses get their usual form. A query is always written in UTF-8, while a browser
takes the character set of the page.

A tree has at most a million nodes (`most_nodes`), and `is_cut` says that the page had more. Elements deeper than 512 become siblings, and an element
has at most 256 attributes. A page needs no recursion, and one variable for each thread is enough to read pages in parallel.

## Formulas and code

```fortran
use tex_formulas
type(tex_tree) :: tree
type(html_text) :: out

call formula_to_mathml('\frac{a}{b} \tag{1}', .true., tree, out, is_right)   ! out%bytes(1:out%length) is <math display="block">...</math>
out%length = 0
call formula_to_plain('x^2 \leq \alpha_i', tree, out, is_right)           ! x² ≤ αᵢ
```

`tex_formulas` reads the TeX of web pages: LaTeX with the commands of AMS, those of Wikipedia, KaTeX and MathJax and what LaTeXML writes. It gives
[MathML Core](https://www.w3.org/TR/mathml-core/), which browsers show without a script, with the TeX as its annotation. The page needs `tex_style`
among its styles. A formula that cannot be read, with unknown commands or definitions of its own, is refused as a whole and adds nothing, so that the caller can show the TeX. A formula has at most 20000 bytes and a
depth of 48. If `tree%tag > 0`, `add_tag` adds the number of the equation.

`colour_code(name, code, out)` of `code_colours` puts comments, strings, numbers and keywords into `<span class="code-c">` and the like, by the name that
stands behind the fence of a code block. Its text stays the same, and code in an unknown language gets no colours. `code_style` has the colours for
light and dark pages, with a contrast of at least 6 to 1 on white and on #1a1d21.

```sh
tools/standards.sh FOLDER                 # fetches the published tests
WEB_STANDARDS=FOLDER fpm test
fpm run --profile release html_speed -- FILE...
```

`tools/tables.py` writes the tables of names, references and character sets from the published ones, `tools/asian_tables.py` those of the character
sets of East Asia, `tools/unicode_tables.py` those for names of hosts from the Unicode tables. `tools/tex_tables.py` writes the names
of the signs of TeX from the table of [KaTeX](https://github.com/KaTeX/KaTeX).
