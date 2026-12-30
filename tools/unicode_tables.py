"""Writes src/unicode_table.f90: python3 -I tools/unicode_tables.py FOLDER, with these files of www.unicode.org/Public in FOLDER:
idna/latest/IdnaMappingTable.txt  and of UCD/latest/ucd: UnicodeData.txt, DerivedNormalizationProps.txt,
extracted/DerivedJoiningType.txt"""
import pathlib
import sys

given = pathlib.Path(sys.argv[1])
target = pathlib.Path(__file__).resolve().parent.parent / 'src' / 'unicode_table.f90'
BIDI = ['L', 'R', 'AL', 'AN', 'EN', 'ES', 'CS', 'ET', 'ON', 'BN', 'NSM']
JOINING = ['U', 'L', 'D', 'R', 'T', 'C']


def lines(name):
    for line in (given / name).read_text(encoding='utf-8').split('\n'):
        fields = [f.strip() for f in line.split('#')[0].split(';')]
        if fields[0]:
            first, _, last = fields[0].partition('..')
            yield int(first, 16), int(last or first, 16), fields[1:]


def numbers(name, values):
    rows, row = [], ''
    for i, v in enumerate(values):
        item = str(v) + (', ' if i + 1 < len(values) else '')
        if len(row) + len(item) > 124:
            rows.append(row.rstrip())
            row = ''
        row += item
    rows.append(row)
    body = ' &\n    '.join(rows)
    return f'  integer, parameter, public :: {name}({len(values)}) = [ &\n    {body}]\n'


def ranges(values):
    """First code point and value of each range of equal values."""
    kept = [(c, v) for i, (c, v) in enumerate(values) if i == 0 or values[i - 1][1] != v]
    return [c for c, _ in kept], [v for _, v in kept]


def idna():
    rules, sequences = [], []
    for first, last, (status, *rest) in lines('IdnaMappingTable.txt'):
        if status == 'mapped':
            to = tuple(int(c, 16) for c in rest[0].split())
            if len(to) == 1 and first == last:
                rule = 2000000 + to[0] - first
            else:
                if to not in sequences:
                    sequences.append(to)
                rule = 3 + sequences.index(to)
        else:
            rule = {'valid': 0, 'deviation': 0, 'ignored': 1, 'disallowed': 2}[status]
        rules.append((first, rule))
    starts = [1]
    for s in sequences:
        starts.append(starts[-1] + len(s))
    first, rule = ranges(rules)
    return ('  ! rule 0: valid, 1: ignored, 2: forbidden, 3 and more: the sequence rule - 2, from 1000000: add rule - 2000000\n'
            + numbers('idna_first', first) + numbers('idna_rule', rule) + numbers('sequence_start', starts)
            + numbers('sequence_codes', [c for s in sequences for c in s]))


def signs():
    ccc, marks, bidi, joining, parts = {}, set(), {}, {}, {}
    begin = None
    for c, _, f in lines('UnicodeData.txt'):
        if f[0].endswith('First>'):
            begin = c
            continue
        for k in range(begin if begin is not None else c, c + 1):
            bidi[k] = f[3]
        begin = None
        if f[1][0] == 'M':
            marks.add(c)
        if f[2] != '0':
            ccc[c] = int(f[2])
        if f[4] and f[4][0] != '<':
            parts[c] = [int(x, 16) for x in f[4].split()]
    for first, last, (kind,) in lines('DerivedJoiningType.txt'):
        for c in range(first, last + 1):
            joining[c] = kind
    values = []
    for c in range(0x110000):
        b = BIDI.index(bidi.get(c, 'ON')) if bidi.get(c, 'ON') in BIDI else BIDI.index('ON')
        values.append((c, ccc.get(c, 0) + 256 * (c in marks) + 512 * b + 8192 * JOINING.index(joining.get(c, 'U'))))
    first, value = ranges(values)
    return ('  ! combining class + 256 for a mark + 512*direction (' + ' '.join(BIDI) + ') + 8192*joining (' + ' '.join(JOINING)
            + ')\n' + numbers('sign_first', first) + numbers('sign_value', value)), parts


def composition(parts):
    excluded = set()
    for first, last, (name, *_) in lines('DerivedNormalizationProps.txt'):
        if name == 'Full_Composition_Exclusion':
            excluded.update(range(first, last + 1))

    def whole(c):
        return [x for p in parts[c] for x in whole(p)] if c in parts else [c]
    codes = sorted(parts)
    starts, all_parts = [1], []
    for c in codes:
        all_parts += whole(c)
        starts.append(len(all_parts) + 1)
    pairs = sorted((*parts[c], c) for c in codes if len(parts[c]) == 2 and c not in excluded)
    return (numbers('split_sign', codes) + numbers('split_start', starts) + numbers('split_codes', all_parts)
            + numbers('pair_first', [p[0] for p in pairs]) + numbers('pair_second', [p[1] for p in pairs])
            + numbers('pair_whole', [p[2] for p in pairs]))


table, parts = signs()
target.write_text('! Written by tools/unicode_tables.py. Do not edit.\nmodule unicode_table\n  implicit none\n  private\n\n'
                  + idna() + table + composition(parts) + 'end module unicode_table\n')
