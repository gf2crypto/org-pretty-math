"""Inspect candidate definitions for each document/template combination."""
from collections import Counter, defaultdict
from pathlib import Path
import re
import sys

from inventory import COMMAND, parse_org, sources
from preambles import Preamble


def scan(docs, roots):
    templates = parse_org(sorted({p for path, _, _ in docs
                                  for p in (path.parent / 'build').glob('*.org')
                                  if not p.name.startswith('.')}))
    cache = {p: (h, None) for p, h, _ in docs}
    cache.update(templates)
    variants = defaultdict(set)
    for i, (path, headers, formulas) in enumerate(docs, 1):
        freq = Counter(c for _, body in formulas for c in COMMAND.findall(body))
        slides = any(k == 'STARTUP' and 'beamer' in v.lower().split() for k, v in headers)
        choices = [p for p, (keys, _) in templates.items() if p.parent.parent == path.parent
                   and slides == any(k == 'LATEX_CLASS' and v == 'beamer' for k, v in keys)]
        for template in [None, *choices]:
            profile = Preamble(path.parent, roots, cache)
            label = str(i) + '/' + (template.stem if template else '-')
            if template and any(k == 'INCLUDE' for k, _ in templates[template][0]):
                print(label, 'rejected by paper-export (INCLUDE)')
                continue
            cls = profile.scan(path, template)
            rules = sorted(freq.keys() & profile.rules.keys())
            print(label, cls, len(profile.files), ' '.join(f'{c}:{freq[c]}' for c in rules),
                  'missing', sorted(profile.missing), 'cycles', sorted(profile.cycles))
            for c in rules:
                for file, kind, sig, body in profile.rules[c]:
                    variants[c, file, kind, sig, body].add(i)
    for (name, file, kind, sig, body), ids in sorted(variants.items()):
        print(name, file, kind, sig, re.sub(r'[^a-zA-Z@]', '', ' '.join(
            COMMAND.findall(body)))[:55], sorted(ids))


if __name__ == '__main__':
    split = sys.argv.index('--')
    scan(list(sources(sys.argv[split + 1:])), [Path(p).resolve() for p in sys.argv[1:split]])
