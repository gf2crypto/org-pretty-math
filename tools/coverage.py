"""Estimate whole-formula coverage. This is a vocabulary screen, not a renderer."""
from collections import Counter
import re
import sys

from inventory import COMMAND, sources

GROUPS = {
    'Греческие буквы': '''alpha beta gamma delta epsilon varepsilon zeta eta theta
        vartheta iota kappa varkappa lambda mu nu xi pi rho sigma tau phi varphi
        chi psi omega Gamma Delta Theta Lambda Pi Sigma Phi Psi Omega''',
    'Символы и отношения': '''ell in le ge mid cdot oplus otimes times circ star
        cap cup setminus subseteq supseteq subset supset subsetneq supsetneq
        ne neq approx sim equiv notin emptyset varnothing pm mp perp top bot
        infty ast ll gg nabla partial forall exists leqslant geqslant to gets
        mapsto Rightarrow rightarrow leftarrow Leftrightarrow iff longrightarrow
        downarrow uparrow Leftarrow longleftrightarrow Longrightarrow Longleftrightarrow
        longmapsto leftrightarrow wedge vee sqcup odot nmid ni prec preceq
        preccurlyeq thicksim cong gtrsim lesssim hookrightarrow rightsquigarrow
        bullet Box triangleq''',
    'Многоточия': 'ldots cdots dots dotsc dotsb dotsm vdots ddots',
    'Скобки': '{ } | langle rangle lceil rceil lfloor rfloor lvert rvert vert Vert lVert rVert',
    'Размер скобок': 'left right middle bigl bigr bigm Bigl Bigr Bigm big Big bigg biggl biggr',
    'Пробелы': ', ; ! quad qquad',
    'Операторы': 'log exp ln min max dim ker det deg mod bmod gcd sup inf arg lim liminf limsup',
    'Знак с индексами': 'sum prod int iint bigcup bigcap bigoplus bigotimes bigwedge bigsqcup',
    'Алфавит': 'mathcal mathbb mathrm mathbf mathsf mathfrak boldsymbol symup symbfit',
    'Текст': 'text operatorname textrm textsf',
    'Акцент': 'widehat hat widetilde tilde overline bar dot',
    'Пользовательские': 'vect matr code str elt',
}
CATEGORY = {word: group for group, words in GROUPS.items() for word in words.split()}
CATEGORY[' '] = 'Пробелы'
BASE = {word for word, group in CATEGORY.items() if group != 'Пользовательские'}
EXTENDED = set(CATEGORY)
TRACK = 'vect matr code elt str Pr wt supp gf F bfe eect gatr hatr getsR Enc Gen Dec'.split()

# These annotations describe the sample, independently of the vocabulary
# used for the estimate. A signature is not permission to expand a macro.
DETAILS = [
    ('Дробь или биномиальный коэффициент', '2', 'frac tfrac sfrac dfrac binom tbinom'),
    ('Корень', '[1]+1', 'sqrt'),
    ('Вертикальная компоновка', '1', 'underbrace overbrace substack boxed'),
    ('Надпись', '2', 'stackrel underset'),
    ('Стрелка с надписью', '[1]+1', 'xleftarrow xrightarrow'),
    ('Режим набора', '0', 'limits nolimits rm scriptsize small textstyle normalsize displaystyle footnotesize'),
    ('Оформление аргумента', '1', 'pmb mathop mathbin mathpunct mathord textsc mbox'),
    ('Символ или отношение', '0', 'colon $ % & # lll ggg backsimeq'),
    ('Модификатор отношения', '1', 'not'),
    ('Сравнение по модулю', '1', 'pmod'),
    ('Граница окружения', '1+', 'begin end'),
    ('Знак конца доказательства', '0', 'qed qedhere'),
    ('Имя алгоритма или эксперимента', '0', '''Enc Gen Dec Mac MacForge Verify
        PubKEAV PrivK PrivKEAV Sign SignForge PubKLR PrivKCPA PrivKCCA GetBits Init
        Dist RSAinv MacSForge HashColl Ident Trans EncForge PubK cgen decode nied mcel'''),
    ('Название функции', '1', 'fnc'),
    ('Вероятность', '0/2', 'Pr'),
    ('Математическое ожидание', '2', 'Exp'),
    ('Оператор', '0', 'eval ord dist'),
    ('Оператор или функция', '0/1', 'wt rank supp'),
    ('Случайный выбор', '0', 'getsR'),
    ('Пренебрежимо малая функция', '0', 'negl'),
    ('Вектор', '0', 'aect bect cect eect gect hect mect sect svect uect xect yect'),
    ('Матрица', '0', 'aatr batr eatr fatr gatr hatr gpub hpub Gpub'),
    ('Полужирный символ', '0', 'bfa bfb bfc bfe bfu bfx bfy bfz bfzero'),
    ('Код', '0', 'HRM hode'),
    ('Поле', '1', 'GF'),
    ('Поле или группа', '[1]', 'gf gl'),
    ('Множество или структура', '0', 'F R N Z GL'),
    ('Линейное пространство', '1', 'vecspace'),
    ('Округление', '1', 'ceil floor'),
    ('Скалярное произведение', '2', 'scalarmul'),
    ('Транспонирование', '1', 'tran'),
    ('Равенство по определению', '0', 'bydef'),
    ('Масштабирование', '2', 'scalemath'),
    ('Ссылка на файл', '1', 'input'),
    ('Метка', '1', 'label'),
    ('Проекция', '0', 'proj'),
    ('Перенос строки', '[1]', '\\'),
    ('Граница таблицы', '0', 'hline'),
    ('Диапазон столбцов', '1', 'cline'),
    ('Объединение ячеек', '3', 'multicolumn'),
    ('Разметка матрицы', '?', 'SubMatrix CodeAfter CodeBefore Block Body OverBrace Nrows'),
    ('Цвет', '[1]+1', 'color columncolor'),
    ('Цвет текста', '[1]+2', 'textcolor'),
    ('Состояние набора', '0', 'centering normalcolor arraystretch'),
    ('Граница формулы', '0', '( )'),
    ('Горизонтальный интервал', '1', 'hspace'),
    ('Интервал TeX', 'размер', 'hskip'),
    ('Счётчик', '2', 'setcounter'),
    ('Подпись', '[1]+1', 'caption'),
    ('Описание команды', '?', 'renewcommand'),
    ('Элементы слайдов', '?', 'only alert uncover'),
    ('Схема или аннотация', '?', 'node draw eqnmarkbox eqnmark tikzmarknode'),
    ('Псевдокод', '?', '''pcreturn procedure KwData Return KwOutput pchspace KwResult
        pcif If pcthen pcalgostyle While pcind'''),
    ('Криптографическое обозначение', '?', 'pk enc kgen dec sk sample adv'),
    ('Множество', '?', 'set NN'),
    ('Возможная опечатка', '?', 'rigtharrow vecpsace eetc'),
]
DETAIL = {name: (label, sig) for label, sig, words in DETAILS for name in words.split()}


def describe(name):
    if name not in CATEGORY:
        return DETAIL.get(name, ('Требует проверки', '?'))
    label = CATEGORY[name]
    if name in ('vect', 'matr'):
        return label, '1/[1]'
    if name == 'code':
        return label, '1/0'
    if label in ('Алфавит', 'Текст', 'Акцент', 'Размер скобок', 'Пользовательские'):
        return label, '1'
    return label, '0'


def eligible(mark, body):
    if mark == 'env' or '\n' in body.strip() or re.search(r'[&$#]', body):
        return False
    depth = 0
    for ch in COMMAND.sub('', body):
        depth += (ch == '{') - (ch == '}')
        if depth < 0:
            return False
    return depth == 0


def report(docs, table=False):
    totals, allcounts, blockers = Counter(), [], Counter()
    for i, (_, _, formulas) in enumerate(docs, 1):
        counts, stats = Counter(), Counter()
        for mark, body in formulas:
            words = COMMAND.findall(body)
            counts.update(words)
            stats['formulas'] += 1
            stats['commands'] += len(words)
            stats['known'] += sum(word in EXTENDED for word in words)
            if eligible(mark, body):
                stats['single'] += 1
                stats['plain'] += not words
                stats['base'] += set(words) <= BASE
                stats['extended'] += set(words) <= EXTENDED
                missing = set(words) - EXTENDED
                if len(missing) == 1:
                    blockers.update(missing)
        totals.update(stats)
        allcounts.append(counts)
        if not table:
            print(i, *(stats[k] for k in ('formulas', 'commands', 'single', 'plain',
                                         'base', 'extended', 'known')),
                  ' '.join(f'{c}:{counts[c]}' for c in TRACK if counts[c]))
    combined = sum(allcounts, Counter())
    if table:
        print('Команда', 'Группа', 'Аргументы', 'В прогнозе', 'Всего',
              *range(1, len(docs) + 1), sep='\t')
        for c, n in combined.most_common():
            print('\\' + (c if c != ' ' else '␠'), *describe(c),
                  'да' if c in EXTENDED else 'нет', n,
                  *(counts[c] for counts in allcounts), sep='\t')
    else:
        print(dict(totals), len(combined), blockers.most_common(24))


if __name__ == '__main__':
    args = sys.argv[1:]
    table = args[:1] == ['--table']
    report(list(sources(args[1:] if table else args)), table)
