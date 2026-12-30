"""Writes the tables of src/ from the published ones: python3 -I tools/tables.py FOLDER, with these files in FOLDER:
entities.json                https://html.spec.whatwg.org/entities.json
encodings.json, index-*.txt  https://encoding.spec.whatwg.org
IdnaMappingTable.txt         https://www.unicode.org/Public/idna/latest/IdnaMappingTable.txt"""
import json
import pathlib
import sys
import unicodedata

given = pathlib.Path(sys.argv[1])
src = pathlib.Path(__file__).resolve().parent.parent / 'src'
HEAD = '! Written by tools/tables.py. Do not edit.\n'


def quoted(name, text):
    """A constant text, in lines of at most 132 signs."""
    parts, line = [], ''
    for c in text:
        c = "''" if c == "'" else c
        if len(line) + len(c) > 122:
            parts.append(line)
            line = ''
        line += c
    parts.append(line)
    body = "'// &\n    '".join(parts)
    return f"  character(len=*), parameter, public :: {name} = &\n    '{body}'\n"


def numbers(name, values, kind=''):
    lines, line = [], ''
    for i, v in enumerate(values):
        item = str(v) + (', ' if i + 1 < len(values) else '')
        if len(line) + len(item) > 124:
            lines.append(line.rstrip())
            line = ''
        line += item
    lines.append(line)
    body = ' &\n    '.join(lines)
    return f"  integer{kind}, parameter, public :: {name}({len(values)}) = [ &\n    {body}]\n"


def write(name, uses, body):
    text = f'{HEAD}module {name}\n{uses}  implicit none\n  private\n\n{body}end module {name}\n'
    lines = text.splitlines()
    assert max(map(len, lines)) <= 132 and len(lines) < 500, (name, len(lines))
    (src / f'{name}.f90').write_text(text)


def entities():
    table = json.loads((given / 'entities.json').read_text())
    names = sorted(table, key=lambda s: s.encode())
    starts, codes, more = [1], [], []
    for n in names:
        starts.append(starts[-1] + len(n) - 1)
        c = table[n]['codepoints']
        codes.append(c[0])
        more.append(c[1] if len(c) > 1 else 0)
    first = [0] * 59
    for i, n in enumerate(names):
        for c in range(ord(n[1]) - 64, 59):
            first[c] = i + 1
    # first(c) is the last name that begins with a letter up to achar(64 + c)
    seconds = [(i + 1, m) for i, m in enumerate(more) if m]
    write('html_entity_table', '', quoted('entity_names', ''.join(n[1:] for n in names))
          + numbers('entity_starts', starts) + numbers('entity_codes', codes)
          + numbers('entities_with_two', [i for i, _ in seconds]) + numbers('second_codes', [m for _, m in seconds])
          + numbers('last_of_letter', [0] + first[1:]))


SPECIAL = '''address applet area article aside base basefont bgsound blockquote body br button caption center col colgroup dd
details dir div dl dt embed fieldset figcaption figure footer form frame frameset h1 h2 h3 h4 h5 h6 head header hgroup hr html
iframe img input keygen li link listing main marquee menu meta nav noembed noframes noscript object ol p param plaintext pre
script search section select source style summary table tbody td template textarea tfoot th thead title tr track ul wbr
xmp'''.split()
SCOPE = 'applet caption html table td th marquee object select template'.split()
IMPLIED = 'dd dt li optgroup option p rb rp rt rtc'.split()
THOROUGH = 'caption colgroup tbody td tfoot th thead tr'.split()
FORMATTING = 'a b big code em font i nobr s small strike strong tt u'.split()
BLOCKS = '''address article aside blockquote center details dialog dir div dl fieldset figcaption figure footer header hgroup
main menu nav ol p search section summary ul'''.split()
BREAKOUT = '''b big blockquote body br center code dd div dl dt em embed h1 h2 h3 h4 h5 h6 head hr i img li listing menu meta
nobr ol p pre ruby s small span strong strike sub sup table tt u ul var'''.split()
OTHERS = '''abbr audio bdi bdo canvas cite data datalist del dfn image ins kbd label legend map mark meter output picture
progress q ruby samp slot span sub sup time var video math svg mi mo mn ms mtext mglyph malignmark annotation-xml desc
foreignobject'''.split()
MARKS = dict(special=SPECIAL, scope=SCOPE, implied=IMPLIED, thorough=THOROUGH, formatting=FORMATTING, block=BLOCKS,
             breakout=BREAKOUT)


def tags():
    names = sorted(set(sum(MARKS.values(), OTHERS)))
    width = max(map(len, names))
    marks = [sum(1 << i for i, m in enumerate(MARKS.values()) if n in m) for n in names]
    body = f'  integer, parameter, public :: tag_length = {width}, tag_count = {len(names)}\n'
    items = [f'tag_{n.replace("-", "_")} = {i + 1}' for i, n in enumerate(names)]
    items += [f'is_{m} = {i}' for i, m in enumerate(MARKS)]
    for i in range(0, len(items), 5):
        body += '  integer, parameter, public :: ' + ', '.join(items[i:i + 5]) + '\n'
    body += f'  character(len={width}), parameter, public :: tag_names({len(names)}) = [ &\n'
    padded = [f"'{n.ljust(width)}'" for n in names]
    rows = [', '.join(padded[i:i + 6]) for i in range(0, len(padded), 6)]
    body += ',  &\n'.join('    ' + r for r in rows) + ']\n'
    write('html_tag_table', '', body + '  ! bit is_special and so on of each tag\n' + numbers('tag_marks', marks))


ONE_BYTE = '''ibm866 iso-8859-2 iso-8859-3 iso-8859-4 iso-8859-5 iso-8859-6 iso-8859-7 iso-8859-8 iso-8859-10 iso-8859-13
iso-8859-14 iso-8859-15 iso-8859-16 koi8-r koi8-u macintosh windows-874 windows-1250 windows-1251 windows-1252 windows-1253
windows-1254 windows-1255 windows-1256 windows-1257 windows-1258 x-mac-cyrillic'''.split()


def charsets():
    labels, codes, names = [], [], []
    order = [n.lower() for n in ONE_BYTE] + ['utf-8', 'utf-16le', 'utf-16be', 'x-user-defined', 'replacement']
    for group in json.loads((given / 'encodings.json').read_text()):
        for e in group['encodings']:
            name = e['name'].lower()
            same = {'iso-8859-8-i': 'iso-8859-8'}.get(name, name)
            if same not in order:
                order.append(same)
            for label in e['labels']:
                labels.append((label, order.index(same) + 1))
    for n in ONE_BYTE:
        row = [0xFFFD] * 128
        for line in (given / f'index-{n}.txt').read_text().split('\n'):
            if line.strip() and line[0] != '#':
                i, c = line.split('\t')[:2]
                row[int(i)] = int(c, 16)
        codes += row
    labels.sort()
    body = f'  integer, parameter, public :: one_byte_charsets = {len(ONE_BYTE)}\n'
    body += ''.join(f'  integer, parameter, public :: charset_{n.replace("-", "_")} = {order.index(n) + 1}\n'
                    for n in ('windows-1252', 'utf-8', 'utf-16le', 'utf-16be', 'x-user-defined', 'replacement', 'gbk', 'gb18030',
                              'big5', 'euc-jp', 'iso-2022-jp', 'shift_jis', 'euc-kr'))
    body += quoted('charset_names', ''.join(n.ljust(16) for n in order))
    body += '  ! each label between blanks, in the order of charset_of_label\n'
    body += quoted('charset_labels', ' ' + ' '.join(label for label, _ in labels) + ' ')
    body += numbers('charset_of_label', [c for _, c in labels])
    body += '  ! the signs of the bytes 128 to 255 of each charset of one byte\n' + numbers('charset_codes', codes)
    write('html_charset_table', '', body)


entities()
tags()
charsets()
