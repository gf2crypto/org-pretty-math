"""Local Org inventory. Keep document contents in memory and emit aggregates only."""
from collections import Counter, defaultdict
from pathlib import Path
import json
import re
import subprocess
import sys


def parse_org(paths):
    if not paths:
        return {}
    args = ['emacs', '-Q', '--batch', '-l', str(Path(__file__).with_suffix('.el'))]
    raw = subprocess.check_output(args + list(map(str, paths)), encoding='utf-8')
    data = [json.loads(row) for row in raw.split('\n') if row]
    assert len(data) == len(paths)
    return dict(zip(paths, data))


COMMAND = re.compile(r'\\([A-Za-z]+|[^\n])')


def strip_comments(text):
    return re.sub(r'\\.|%[^\n]*', lambda m: '' if m[0][0] == '%' else m[0], text)


def sources(arguments):
    paths = sorted({Path(a).resolve() for a in arguments
                    if Path(a).name.lower() not in ('readme.org', 'worklog.org')})
    for path, (headers, formulas) in parse_org(paths).items():
        if formulas:
            yield path, headers, [(mark, strip_comments(body)) for mark, body in formulas]


def inventory(documents):
    totals = Counter()
    shapes = Counter()
    for i, (path, headers, formulas) in enumerate(documents, 1):
        freq = Counter(c for _, body in formulas for c in COMMAND.findall(body))
        for _, body in formulas:
            for m in re.finditer(r'\\(vect|matr|code)(?![a-zA-Z])\s*(.)', body):
                shapes[m[1], m[2] if m[2] in '{[*' else 'other'] += 1
        totals.update(freq)
        print(i, path.parent.name[:18], path.stem[:14], len(formulas),
              sum(freq.values()), dict(Counter(m for m, _ in formulas)))
    print('forms', shapes)
    print('all', len(totals), sum(totals.values()))
    print(' '.join(f'{c}:{n}' for c, n in totals.most_common()))


if __name__ == '__main__':
    inventory(list(sources(sys.argv[1:])))
