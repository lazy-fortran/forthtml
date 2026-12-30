# forthtml

HTML as browsers read it, in Fortran: from the bytes of a page to a tree of elements and texts, however broken the page is.

It follows the [HTML standard](https://html.spec.whatwg.org/multipage/parsing.html) of the WHATWG and passes the published tests of
[html5lib](https://github.com/html5lib/html5lib-tests) for tokens and character sets and those of the
[web platform](https://github.com/web-platform-tests/wpt) for trees. Not covered are pages that change while they are read (`document.write`) and the new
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

A tree has at most a million nodes (`most_nodes`), and `is_cut` says that the page had more. Elements deeper than 512 become siblings, and an element
has at most 256 attributes. A page needs no recursion, and one variable for each thread is enough to read pages in parallel.

```sh
tools/standards.sh FOLDER                 # fetches the published tests
WEB_STANDARDS=FOLDER fpm test
fpm run --profile release html_speed -- FILE...
```

`tools/tables.py` writes the tables of names, references and character sets from the published ones.
