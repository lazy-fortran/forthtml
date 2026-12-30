"""Writes src/html_asian_tables.f90 from the published indexes: python3 -I tools/asian_tables.py FOLDER, with these files in FOLDER:
index-jis0208.txt, index-jis0212.txt, index-euc-kr.txt, index-big5.txt, index-gb18030.txt, index-gb18030-ranges.txt
from https://encoding.spec.whatwg.org"""
import pathlib
import sys

given = pathlib.Path(sys.argv[1])
src = pathlib.Path(__file__).resolve().parent.parent / 'src'
SIZES = {'jis0208': 11280, 'jis0212': 8836, 'euc-kr': 23940, 'big5': 19782, 'gb18030': 23940}


def rows(name):
    for line in (given / f'index-{name}.txt').read_text().split('\n'):
        if line.strip() and line[0] != '#':
            pointer, code = line.split('\t')[:2]
            yield int(pointer), int(code, 16)


def table(name):
    codes = [0] * SIZES[name]
    for pointer, code in rows(name):
        codes[pointer] = code
    text = ''.join(chr(48 + (c >> 12)) + chr(48 + (c >> 6 & 63)) + chr(48 + (c & 63)) for c in codes)
    body = "'// &\n    '".join(text[i:i + 120] for i in range(0, len(text), 120))
    return f"  character(len=*), parameter, public :: index_{name.replace('-', '_')} = &\n    '{body}'\n"


def ranges():
    pairs = [k for row in rows('gb18030-ranges') for k in row]
    lines = [', '.join(map(str, pairs[i:i + 14])) for i in range(0, len(pairs), 14)]
    return ('  ! the first pointer and the first sign of each range of gb18030 with four bytes\n'
            f'  integer, parameter, public :: gb18030_ranges(2, {len(pairs) // 2}) = reshape([ &\n    '
            + ', &\n    '.join(lines) + f'], [2, {len(pairs) // 2}])\n')


text = ('! Written by tools/asian_tables.py. Do not edit.\n'
        '! The sign of a pointer p is in index(3*p + 1:3*p + 3), three digits to the base 64 from achar(48) on. 0: none\n'
        'module html_asian_tables\n  implicit none\n  private\n\n' + ''.join(map(table, SIZES)) + ranges()
        + 'end module html_asian_tables\n')
assert max(map(len, text.splitlines())) <= 132
(src / 'html_asian_tables.f90').write_text(text)
