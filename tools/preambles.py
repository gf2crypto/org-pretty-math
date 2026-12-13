"""Static inventory of local preambles. No expansion, TeX or file-local code."""
from collections import defaultdict
from itertools import groupby
import re
from pathlib import Path

from inventory import parse_org, strip_comments

DEFINITION = re.compile(
    r'\\(newcommand|renewcommand|providecommand|DeclareMathOperator|def|'
    r'DeclareRobustCommand|NewDocumentCommand)\*?\s*(?:\{\s*\\([a-zA-Z@]+)\s*\}|\\([a-zA-Z@]+))')
DEPENDENCY = re.compile(
    r'\\(input|RequirePackage|usepackage|LoadClass|documentclass)\s*'
    r'(?:\[[^\]]*\]\s*)?\{([^{}\\#]+)\}')


def group(text, start):
    """Return one balanced group and the first position after it."""
    stack = []
    pos = start
    while pos < len(text):
        c = text[pos]
        pos += 1
        if c == '\\':
            pos += 1
        elif c == '{' or (c == '[' and not stack):
            stack.append('}' if c == '{' else ']')
        elif stack and c == stack[-1]:
            stack.pop()
            if not stack:
                return text[start + 1:pos - 1], pos
    raise ValueError('incomplete group')


def definitions(text):
    # Substitutions for PDF bookmarks do not apply to a math fragment.
    for m in reversed(list(re.finditer(r'\\pdfstringdefDisableCommands\s*(?=\{)', text))):
        try:
            _, end = group(text, m.end())
            text = text[:m.start()] + '\n' + text[end:]
        except ValueError:
            pass
    for match in DEFINITION.finditer(text):
        kind, first, second = match.groups()
        name = first or second
        pos = match.end()

        def skip():
            nonlocal pos
            while pos < len(text) and text[pos].isspace():
                pos += 1

        skip()
        try:
            sig = '0'
            if kind == 'def':
                args = re.match(r'(?:#[1-9])*', text[pos:])[0]
                sig = str(len(args) // 2)
                pos += len(args)
            elif kind == 'NewDocumentCommand':
                if text[pos] != '{':
                    continue
                sig, pos = group(text, pos)
            elif text[pos] == '[':
                sig, pos = group(text, pos)
                skip()
                if text[pos] == '[':
                    default, pos = group(text, pos)
                    sig += '[' + default + ']'
            skip()
            if text[pos] != '{':
                continue
            body, _ = group(text, pos)
            yield name, kind, sig, re.sub(r'\s+', ' ', body.replace('##', '#')).strip()
        except (ValueError, IndexError):
            continue


class Preamble:
    """Collect candidates, without assuming that conditional definitions run."""

    def __init__(self, project, roots, cache):
        self.project = project
        self.roots = [project, *roots]
        self.cache = cache
        self.seen = set()
        self.missing = set()
        self.cycles = set()
        self.external = set()
        self.files = []
        self.rules = defaultdict(list)
        self.options = defaultdict(list)

    def locate(self, name, folders):
        if not name or ':' in name or name.startswith('//'):
            return None
        for folder in folders:
            path = (folder / Path(name).expanduser()).resolve()
            if any(root in path.parents for root in self.roots) and path.is_file():
                return path
        return None

    def org(self, path, parents=()):
        if path in parents:
            self.cycles.add(path.name)
            return
        if path in self.seen:
            return
        self.seen.add(path)
        self.files.append(path)
        if path not in self.cache:
            self.cache.update(parse_org([path]))
        for key, value in self.cache[path][0]:
            if key in ('SETUPFILE', 'INCLUDE'):
                m = re.match(r'"([^"]+)"|(\S+)', value)
                if not m:
                    continue
                name = (m[1] or m[2]).split('::')[0]
                child = self.locate(name, [path.parent, self.project])
                if child and child.suffix in ('.org', '.setup'):
                    self.org(child, (*parents, path))
                else:
                    self.missing.add(name)
            else:
                self.options[key].append((path, value))

    def tex(self, path, content, parents=()):
        text = strip_comments(content)
        for name, kind, sig, body in definitions(text):
            self.rules[name].append((path.name, kind, sig, body))
        for kind, names in DEPENDENCY.findall(text):
            ext = {'input': '.tex', 'LoadClass': '.cls', 'documentclass': '.cls'}.get(kind, '.sty')
            for name in map(str.strip, names.split(',')):
                target = name if name.endswith(ext) else name + ext
                child = self.locate(target, [self.project, path.parent, *self.roots[1:]])
                if not child:
                    if kind == 'input' or '/' in name or name.startswith('cmcmsu'):
                        self.missing.add(target)
                    else:
                        self.external.add(target)
                elif child in parents:
                    self.cycles.add(child.name)
                elif child not in self.seen:
                    self.seen.add(child)
                    self.files.append(child)
                    self.tex(child, child.read_text(errors='replace'), (*parents, child))

    def scan(self, source, template):
        self.org(source)
        if template:
            self.org(template)
        cls = self.options['LATEX_CLASS'][-1][1] if self.options['LATEX_CLASS'] else 'extarticle'
        if cls in ('cu', 'cu-seminar'):
            self.tex(source, r'\input{header_Done/header_full}')
        else:
            actual = {'ruarticle': 'cmcmsuarticle', 'lncs': 'llncs'}.get(cls, cls)
            self.tex(source, r'\documentclass{' + actual + '}')
        for key in ('LATEX_HEADER', 'LATEX_HEADER_EXTRA'):
            for path, block in groupby(self.options[key], key=lambda item: item[0]):
                self.tex(path, '\n'.join(line for _, line in block))
        return cls
