"""Run with python3 -B tools/test_inventory.py from the repository root."""
from pathlib import Path
from tempfile import TemporaryDirectory
import unittest

from coverage import eligible
from inventory import parse_org, strip_comments
from preambles import Preamble, definitions


class InventoryTest(unittest.TestCase):
    def test_parser(self):
        raw = r"""
\newcommand{\abc}[2][{x[y]}]{\foo{#1}{#2}}
\renewcommand\xyz[1]{\alpha}
\providecommand*{\vf}[1]{\symbfit{##1}}
\DeclareMathOperator*{\test}{test}
\def\pair#1#2{#1+#2}
\DeclareRobustCommand{\robust}{\%} % \def\bad{x}
\NewDocumentCommand{\vv}{s O{v}}{\foo{#2}}
\pdfstringdefDisableCommands{\def\gamma{gamma}}
\newcommand{\broken}[1]{
"""
        found = {name: (sig, body) for name, _, sig, body in definitions(strip_comments(raw))}
        self.assertEqual(len(found), 7)
        self.assertEqual(found['abc'], ('2[{x[y]}]', r'\foo{#1}{#2}'))
        self.assertEqual(found['vv'][0], 's O{v}')
        self.assertEqual(found['pair'][0], '2')
        self.assertEqual(found['vf'][1], r'\symbfit{#1}')

    def test_dependencies(self):
        with TemporaryDirectory(dir='.') as tmp:
            root = Path(tmp).resolve()
            main, other = root / 'main.org', root / 'other.setup'
            main.touch()
            other.touch()
            cache = {main: ([('SETUPFILE', 'other.setup')], []),
                     other: ([('INCLUDE', '"main.org"'),
                              ('LATEX_HEADER', r'\input{math}')], [])}
            (root / 'math.tex').write_text(r'\RequirePackage[options]{local}')
            (root / 'local.sty').write_text(r'\input{math}\newcommand{\f}[1]{#1}')
            profile = Preamble(root, [], cache)
            profile.scan(main, None)
            self.assertEqual(profile.cycles, {'main.org', 'math.tex'})
            self.assertEqual(profile.rules['f'][0][:3], ('local.sty', 'newcommand', '1'))
            self.assertIsNone(profile.locate('../PLAN.org', [root]))

    def test_org(self):
        with TemporaryDirectory(dir='.') as tmp:
            file = Path(tmp).resolve() / 'input.org'
            file.write_text(r"""#+LATEX_HEADER: \newcommand{\x}{a}
#+begin_src emacs-lisp
(error "must not run") \(a\)
#+end_src

# \(a\)
=\(b\)= \(\alpha\) and $x$

\[y\]

\begin{align}
x &= 1
\end{align}
""")
            headers, formulas = parse_org([file])[file]
            self.assertEqual(headers, [['LATEX_HEADER', r'\newcommand{\x}{a}']])
            self.assertEqual([mark for mark, _ in formulas], [r'\(', '$', r'\[', 'env'])
            self.assertEqual(formulas[0][1], r'\alpha')

    def test_screen(self):
        self.assertTrue(eligible('$', r'\{x^{q^m}\}'))
        for body in ('x}', 'a\nb', '{x', 'x&y'):
            self.assertFalse(eligible('$', body))
        self.assertFalse(eligible('env', 'x'))


if __name__ == '__main__':
    unittest.main()
