#!/usr/bin/env python3
"""Measure the error recovery of the strict Ada parser.

Take correct programs, make one typing mistake in each copy, and look at the
messages.  Ideally there is one, on the line of the mistake.

    mutate.py [-n COUNT] [-a A2XI] [-s SEED] [-k KIND] [-v] FILE...

-n is the number of mistakes of each kind.  -v shows those with more than one
message, or with one in the wrong place.  A run that ends in any other way than
with a message is always shown.
"""
import argparse, collections, concurrent.futures, os, random, re
import subprocess, tempfile

WORDS = """begin case constant declare else elsif end exception exit for
function if is loop of others package private procedure range record return
subtype then type use when while with array null out renames""".split()
ALL_WORDS = set(WORDS) | set("""abort abs abstract accept access aliased all
and at body delay delta digits do entry generic goto in interface limited mod
new not or overriding parallel pragma protected raise rem renames requeue
reverse select separate some synchronized tagged task terminate until
xor""".split())
TOKEN = re.compile(r'--[^\n]*|"(?:[^"\n]|"")*"|\'.\'|[A-Za-z]\w*|\d[\w.#]*'
                   r'|:=|=>|\.\.|<=|>=|/=|<>|\*\*|<<|>>|[^\s\w]')


def swap(w, rnd):
    i = rnd.randrange(len(w) - 1)
    return w[:i] + w[i + 1] + w[i] + w[i + 2:]


def drop(w, rnd):
    i = rnd.randrange(len(w))
    return w[:i] + w[i + 1:]


def edits(text, rnd):
    """Return a dictionary: kind of mistake -> list of (start, end, new)"""
    toks = [(m.start(), m.end(), m.group().lower())
            for m in TOKEN.finditer(text) if not m.group().startswith('--')]
    res = collections.defaultdict(list)
    depth = 0
    seen = set()
    for i, (a, b, t) in enumerate(toks):
        prev = toks[i - 1][2] if i else ''
        after = toks[i + 1][2] if i + 1 < len(toks) else ''
        if t == '(':
            depth += 1
        if t == ')':
            depth -= 1
        for kind in {';': ['no semicolon'], 'is': ['no is'],
                     'begin': ['no begin'], ')': ['no )'], '(': ['no ('],
                     ',': ['no comma']}.get(t, []):
            if kind != 'no semicolon' or depth == 0:
                res[kind].append((a, b, ''))
        if t in ('then', 'loop') and prev not in ('end', 'and'):
            res['no ' + t].append((a, b, ''))
        if t == 'is' and after not in ('new', 'abstract', 'separate', 'null'):
            line = text[text.rfind('\n', 0, a) + 1:a].lower()
            if re.match(r'\s*(procedure|function)\b', line):
                res['; for is'].append((a, b, ';'))
        if t == ':=':
            res['= for :='].append((a, b, '='))
        if t == '=':
            res[':= for ='].append((a, b, ':='))
        if t == ';':
            res[';;'].append((a, b, ';;'))
            res[': for ;'].append((a, b, ':'))
        if t == 'end':
            j = i
            while toks[j][2] != ';':
                j += 1
            kind = after if after in ('if', 'loop', 'case', 'record') else ''
            res['no end ' + (kind or 'name')].append((a, toks[j][1], ''))
        if re.match(r'[a-z]\w{3,}$', t) and t not in ALL_WORDS:
            if t in seen and prev != "'":
                w = rnd.choice((swap, drop))(text[a:b], rnd)
                if w.lower() not in seen | {t} and w.lower() not in ALL_WORDS \
                        and w[0].isalpha() and w[-1] != '_' and '__' not in w:
                    res['misspelled name'].append((a, b, w))
            seen.add(t)
        if t in WORDS and len(t) > 2:
            for f in (swap, drop):
                w = f(text[a:b], rnd)
                if w.lower() not in WORDS and w.lower() != t:
                    res['misspelled word'].append((a, b, w))
    return res


def run(job):
    a2xi, path, text, kind, (a, b, new) = job
    line = text.count('\n', 0, a) + 1
    with tempfile.TemporaryDirectory() as d:
        name = os.path.join(d, os.path.basename(path))
        with open(name, 'w') as f:
            f.write(text[:a] + new + text[b:])
        try:
            r = subprocess.run([a2xi, name, '-I', os.path.dirname(os.path.abspath(path)),
                                '-command', 'No_Such'], cwd=d,
                               capture_output=True, text=True, timeout=20,
                               errors='replace')
        except subprocess.TimeoutExpired:
            return kind, path, line, 'timeout', []
    out = r.stdout + r.stderr
    msgs = [(int(m.group(1)), m.group(2)) for m in re.finditer(
        re.escape(name) + r':(\d+)(?::\d+)?: (?:Error|Fatal syntax error): '
        r'(?!Library unit)(.*)',
        out)]
    if r.returncode not in (0, 1, 2) or 'nternal' in out \
            or 'xception' in ' '.join(m for _, m in msgs if 'raised' in m):
        return kind, path, line, 'crash', msgs or [(0, out[-300:])]
    return kind, path, line, 'ok', msgs


def main():
    p = argparse.ArgumentParser()
    p.add_argument('-n', type=int, default=20)
    p.add_argument('-a', default='a2xi')
    p.add_argument('-s', type=int, default=1)
    p.add_argument('-k')
    p.add_argument('-v', action='store_true')
    p.add_argument('files', nargs='+')
    args = p.parse_args()
    rnd = random.Random(args.s)
    pool = collections.defaultdict(list)
    for path in args.files:
        text = open(path, errors='replace').read()
        for kind, es in edits(text, rnd).items():
            pool[kind] += [(args.a, path, text, kind, e) for e in es]
    jobs = []
    for kind in sorted(pool):
        if not args.k or args.k in kind:
            jobs += rnd.sample(pool[kind], min(args.n, len(pool[kind])))
    count = collections.defaultdict(collections.Counter)
    with concurrent.futures.ThreadPoolExecutor(
            max(1, (os.cpu_count() or 2) - 1)) as ex:
        for kind, path, line, how, msgs in ex.map(run, jobs):
            c = count[kind]
            c['runs'] += 1
            near = bool(msgs) and abs(msgs[0][0] - line) <= 1
            c['none'] += not msgs
            c['one'] += len(msgs) == 1
            c['near'] += near
            c['good'] += len(msgs) == 1 and near
            c['messages'] += len(msgs)
            if how != 'ok' or args.v and not (near and len(msgs) == 1):
                print(f'{kind}: {path}:{line}: {how}')
                for m in msgs[:6]:
                    print('    %d: %s' % m)
    print('%-16s %5s %5s %5s %5s %5s %6s' % (
        'mistake', 'runs', 'none', 'one', 'near', 'good', 'mean'))
    total = collections.Counter()
    for kind, c in list(count.items()) + [('all', total)]:
        print('%-16s %5d %5d %5d %5d %5d %6.1f' % (
            kind, c['runs'], c['none'], c['one'], c['near'], c['good'],
            c['messages'] / max(1, c['runs'])))
        if c is not total:
            total.update(c)
    print('near: the first message is within a line of the mistake.  '
          'good: near, and the only one.')


main()
