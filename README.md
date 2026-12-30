# forthtml

HTML and URLs as browsers read them, in Fortran: from the bytes of a page to a tree of elements and texts, however broken the page is, and from the
address in a link to the one it means.

It follows the standards of the WHATWG for [HTML](https://html.spec.whatwg.org/multipage/parsing.html) and [URLs](https://url.spec.whatwg.org) and passes the published tests of
[html5lib](https://github.com/html5lib/html5lib-tests) for tokens and character sets and those of the
[web platform](https://github.com/web-platform-tests/wpt) for trees and URLs. Not covered are pages that change while they are read (`document.write`) and the new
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
| `decode_text(bytes, charset, text, length, is_known)` | UTF-8 from UTF-8, UTF-16 and the sets with one byte per character. `is_known` is false for the others, such as GBK and Shift_JIS |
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

```sh
tools/standards.sh FOLDER                 # fetches the published tests
WEB_STANDARDS=FOLDER fpm test
fpm run --profile release html_speed -- FILE...
```

`tools/tables.py` writes the tables of names, references and character sets from the published ones, `tools/unicode_tables.py` those for names of
hosts from the Unicode tables.
