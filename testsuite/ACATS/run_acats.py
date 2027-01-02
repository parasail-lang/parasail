#!/usr/bin/env python3
"""Run the ACATS (Ada Conformity Assessment Test Suite) with a2xi.

The ACATS itself is not part of this repository.  Say where it is with
--suite or the environment variable ACATS_DIR.  Tests run on copies in a
temporary directory; nothing is written in the ACATS directories.

Two modes:

  --parse   Parse each file on its own and count the syntax errors.
  (default) Run each test, and classify the result as one of
              syntax   syntax errors
              pending  "syntax" errors that are all "Not yet supported"
              semantic other compile-time errors
              crash    internal error, or killed by a signal
              timeout  did not finish in time
              noresult ran, but Report.Result was never reached
              failed   Report said FAILED
              n/a      Report said NOT-APPLICABLE
              special  Report said TENTATIVELY PASSED
              passed   Report said PASSED

Only the executable classes (A, C, CX*, CZ, D, E) are run by default.  To
run B tests, which are supposed to be rejected, name their directories (B3
...).  They are graded by the lines of the errors, as one of
              passed   an error for each ERROR tag, and no other errors
              missed   some of the errors were not detected
              extra    all were detected, but there are other errors as well
              nothing  no errors were detected
or as pending, crash, or timeout as above.  This uses the lines of the
location indicators such as {2:6;1}, but not the columns.  For L tests, or for
an official result, give the trace to the ACATS 4.2 grading tools.

A full run takes long.  For a check after a small step, --sample N runs N
tests chosen at random among the executable tests and the B tests, --also DIR
adds all tests in the directory tree DIR (such as ACATS_2Y), and --baseline
FILE shows what differs from the results.tsv of an earlier run.  The seed is
printed; with --seed the same tests are chosen again.

Exit status: 0, unless a test listed in --expect did not pass (1), or the
arguments were wrong (2).
"""

import argparse
import collections
import concurrent.futures
import datetime
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
SOURCE = re.compile(r'\.(ada|a|am|dep|au)$', re.I)
CLASSES = re.compile(r'^(a|c.|cx.|cz|d|e)$', re.I)
ALL_CLASSES = re.compile(r'^(a|b.|bx.|c.|cx.|cz|d|e|l|lx.)$', re.I)
TOKEN = re.compile(r'''--[^\n]*|"[^"\n]*"|'.'|[^"'\-]+|.''', re.S)
PENDING = 'Not yet supported: '
ERROR_TAG = re.compile(
    r'--\s*(OPTIONAL |POSSIBLE |N/A\s*=>\s*)?ERROR\b:?\s*(\[[^]]*\])?\s*'
    r'(?:[^{]*(\{[\d:; ]*\}))?')      # there can be an explanation before it
MESSAGE = re.compile(r'^(\S+?):(\d+):(\d+):?\s+(.*)$')


# Flags of the interpreter for tests whose errors are allowed by an Ada Issue
# that is approved, but is not part of Ada 2022 (AI22-0148-3)
FLAGS = {'B32104A': ['-require-status', 'ada22', '-all-ai-uses'],
         'B330001': ['-require-status', 'ada22']}

DELAYS = {'Switch_To_New_Task': '0.2', 'Clear_Ready_Queue': '0.6'}


def read(path):
    with open(path, encoding='latin-1', newline='') as f:
        text = f.read()
    return text.replace('\r\n', '\n').replace('\r', '\n').replace('\x1a', '')


def lower(text):
    """Lower the case outside literals and comments."""
    def one(m):
        t = m.group(0)
        return t if t[0] in '"\'' or t.startswith('--') else t.lower()
    return TOKEN.sub(one, text)


def without_comments(text):
    def one(m):
        t = m.group(0)
        return '' if t.startswith('--') else t
    return TOKEN.sub(one, text)


def error_tags(text):
    """The (kind, label, first line, last line) of each error tag."""
    result = []
    for number, line in enumerate(text.split('\n'), 1):
        m = ERROR_TAG.search(line)
        if not m or line.lstrip().startswith('--') and not (
                m.group(3) or line.lstrip()[2:].strip().startswith('ERROR:')):
            continue        # The header says something about errors
        # {[start line:]start col[;[end line:]end col]}, where the lines are
        # counted back from this one
        parts = (m.group(3) or '{}').strip('{} ').split(';')
        lines = [number - int(p.split(':')[0]) if ':' in p else number
                 for p in parts]
        result.append(((m.group(1) or '').split(' ')[0], m.group(2),
                       lines[0], lines[1] if len(lines) > 1 else number))
    return result


def find_dirs(suite, pattern):
    """Map from the lower-case name of each matching directory to its path."""
    found = {}
    for base, dirs, _ in os.walk(suite):
        for d in dirs:
            if pattern.match(d):
                found.setdefault(d.lower(), os.path.join(base, d))
    return found


def stem(path):
    return os.path.splitext(os.path.basename(path))[0].upper()


def find_main(files):
    """The file with the main subprogram, and that subprogram's name.

    By the ACATS naming rules it has the same name as its file, and the
    suffix .AM if the test is a modern one with several files."""
    if len(files) == 1:
        return files[0], stem(files[0])
    for path in files:
        if path.lower().endswith('.am'):
            return path, stem(path)
    result = files[-1], stem(files[-1])
    for path in files:
        # The main subprogram of C38108D is in the file C38108D0
        code = without_comments(read(path))
        if not re.search(r'\bseparate\s*\(', code, re.I):
            for name in (stem(path), stem(path) + 'M', stem(path)[:7],
                         stem(path)[:7] + 'M'):
                if re.search(r'\bprocedure\s+' + name + r'\s+is\b', code,
                             re.I):
                    result = path, name
    return result


class Runner:
    def __init__(self, args):
        self.args = args
        self.support = {}
        for d in find_dirs(args.suite, re.compile(r'^support$', re.I)).values():
            for name in os.listdir(d):
                if SOURCE.search(name):
                    self.support[stem(name)] = os.path.join(d, name)
        # The support files that define each other unit, such as Report
        self.units = collections.defaultdict(list)
        for f in sorted(self.support, reverse=True):  # REPSPEC, REPBODY
            if not re.match(r'F[0-9A-Z]\w{4}', f) or f == 'FCNDECL':
                code = without_comments(read(self.support[f]))
                for unit in set(re.findall(
                        r'^(?:package|procedure|function)\s+(?:body\s+)?(\w+)',
                        code, re.I | re.M)):
                    self.units[unit.upper()].append(self.support[f])

    def copy(self, path, work):
        """Copy a source file, and return the name of the copy."""
        name = os.path.basename(path)
        text = read(path)
        if self.args.dialect:
            name = os.path.splitext(name)[0] + '.a2x'
            if self.args.dialect == 'lower':
                text = lower(text)
        if stem(path) == 'IMPDEF':
            # Each implementation may choose these delays
            for constant, value in DELAYS.items():
                text = re.sub(r'(\b' + constant + r'\s*:\s*constant\s+'
                              r'Duration\s*:=\s*)[0-9.]+',
                              r'\g<1>' + value, text, flags=re.I)
        with open(os.path.join(work, name), 'w', encoding='latin-1') as f:
            f.write(text)
        return name

    def execute(self, work, names, tail):
        """Return the exit status (None if out of time) and the output."""
        command = [self.args.interp] + names + tail
        try:
            p = subprocess.run(command, cwd=work, stdin=subprocess.DEVNULL,
                               stdout=subprocess.PIPE,
                               stderr=subprocess.STDOUT,
                               timeout=self.args.timeout)
            return p.returncode, p.stdout.decode('latin-1')
        except subprocess.TimeoutExpired as e:
            return None, (e.stdout or b'').decode('latin-1')

    def save_log(self, name, output):
        if self.args.out:
            path = os.path.join(self.args.out, 'logs', name + '.log')
            with open(path, 'w', encoding='latin-1') as f:
                f.write(output)

    @staticmethod
    def errors(output):
        """The (file, line, column, text) of each error message."""
        result = []
        for line in output.splitlines():
            m = MESSAGE.match(line)
            if m and re.search(r'\berror\b', m.group(4), re.I):
                result.append((m.group(1), int(m.group(2)), int(m.group(3)),
                               m.group(4)))
        return result

    @staticmethod
    def only_pending(errors):
        """Is everything legal, but not something we can handle yet?"""
        return bool(errors) and all(PENDING in e[3] for e in errors)

    def parse(self, group, path):
        with tempfile.TemporaryDirectory() as work:
            name = self.copy(path, work)
            # There is no operation Zzz, so nothing is executed
            status, output = self.execute(work, [name], ['-command', 'Zzz'])
            self.save_log(os.path.basename(path), output)
            with open(os.path.join(work, name), encoding='latin-1') as f:
                lines = f.read().split('\n')
        m = re.search(r'(\d+) syntax errors found', output)
        count = int(m.group(1)) if m else 0
        detail = ''
        errors = self.errors(output)
        if count and errors:
            _, line, _, text = errors[0]
            source = lines[line - 1].strip() if line <= len(lines) else ''
            detail = f'{count} errors, line {line}: {text} | {source}'
        kind = ('timeout' if status is None else 'clean' if not count
                else 'pending' if self.only_pending(errors) else 'syntax')
        return dict(group=group, test=os.path.basename(path), result=kind,
                    detail=detail)

    def run(self, group, base, files):
        with tempfile.TemporaryDirectory() as work:
            main, name = find_main(files)
            # What others depend on first, and the main subprogram last
            order = (self.foundations(files) +
                     [f for f in files if f != main] + [main])
            names = [self.copy(f, work) for f in order]
            start = datetime.datetime.now()
            is_b = group.startswith('B')
            # There is no operation Zzz, so nothing is executed
            status, output = self.execute(
                work, (['-all-errors'] if is_b else []) +
                FLAGS.get(base.upper(), []) + names,
                ['-command', 'Zzz' if is_b else name])
            end = datetime.datetime.now()
            self.save_log(base, output)
            if is_b:
                kind, detail = self.grade(work, names, files, status, output)
        errors = self.errors(output)
        if is_b:
            return dict(group=group, test=base, result=kind, detail=detail,
                        trace=self.trace(
                            names, name,
                            'semantic' if kind != 'nothing' else 'passed',
                            errors, output, start, end))
        kind = self.classify(status, output)
        if kind == 'syntax' and self.only_pending(errors):
            kind = 'pending'
        detail = ''
        if kind == 'failed':
            m = re.search(r'^   \* \S+ (.*)$', output, re.M)
            detail = m.group(1) if m else ''
        elif kind not in ('passed', 'n/a', 'special') and errors:
            detail = '%s:%d: %s' % (errors[0][0], errors[0][1], errors[0][3])
        return dict(group=group, test=base, result=kind, detail=detail,
                    trace=self.trace(names, name, kind, errors, output,
                                     start, end))

    def grade(self, work, names, files, status, output):
        """Grade a B test.  Return the result and the detail."""
        errors = self.errors(output)
        if status is None:
            return 'timeout', ''
        for e in errors:
            if 'Internal' in e[3]:
                return 'crash', '%s:%d: %s' % (e[0], e[1], e[3])
        if status < 0:
            return 'crash', ''
        pending = [e for e in errors if PENDING in e[3]]
        if pending:
            return 'pending', '%s:%d: %s' % (pending[0][0], pending[0][1],
                                             pending[0][3])
        found = {(e[0], e[1]) for e in errors}
        allowed, missed, sets = set(), [], {}
        count = 0
        for name in names:
            with open(os.path.join(work, name), encoding='latin-1') as f:
                text = f.read()
            for kind, label, first, last in error_tags(text):
                lines = {(name, n) for n in range(first, last + 1)}
                allowed |= lines
                if kind == '':
                    count += 1
                    if not lines & found:
                        missed.append((name, last))
                elif kind == 'POSSIBLE':
                    # One of a set is enough
                    where = sets.setdefault((name, label), [(name, last), 0])
                    where[1] += len(lines & found)
        for where, number in sets.values():
            count += 1
            if number == 0:
                missed.append(where)
        extra = sorted(found - allowed)
        detail = ''
        if extra:
            line = extra[0]
            detail = 'extra %d, %s:%d: %s' % (
                len(extra), line[0], line[1],
                [e[3] for e in errors if (e[0], e[1]) == line][0])
        if missed:
            detail = 'missed %d of %d, %s:%d; %s' % (
                len(missed), count, missed[0][0], missed[0][1], detail)
        return ('nothing' if not errors else 'missed' if missed
                else 'extra' if extra else 'passed'), detail

    @staticmethod
    def classify(status, output):
        if status is None:
            return 'timeout'
        for pattern, kind in ((r'^\*{4} .* FAILED \*', 'failed'),
                              (r'^={4} .* PASSED =', 'passed'),
                              (r'^\+{4} .* NOT-APPLICABLE \+', 'n/a'),
                              (r'^!{4} .* TENTATIVELY PASSED !', 'special'),
                              (r'\d+ syntax errors found', 'syntax')):
            if re.search(pattern, output, re.M):
                # Trouble after the result, or a bad status, spoils a pass
                return kind if kind != 'passed' or status == 0 else 'crash'
        if (status < 0 or
                re.search(r'internal|exception raised|raised [A-Z]\w*\.?\w* :',
                          output, re.I)):
            return 'crash'
        return 'semantic' if status == 1 else 'noresult'

    def foundations(self, files):
        """The support files needed, among them the suite's own Report."""
        needed, work = [], list(files)

        def need(path):
            if path in needed:
                needed.remove(path)     # to put it before what needs it
            elif path not in files:
                work.append(path)
            if path not in files:
                needed.insert(0, path)

        while work:
            code = without_comments(read(work.pop()))
            for unit in sorted(set(re.findall(r'\bf[a-z0-9]{5,}', code,
                                              re.I))):
                for f in self.support:
                    if (re.match(r'F[0-9A-Z]\w{4}', f)
                            and unit.upper().startswith(f)
                            and self.support[f] not in needed):
                        need(self.support[f])
            for clause in re.findall(r'\bwith\s+([\w.,\s]+);', code, re.I):
                for unit in clause.split(','):
                    name = unit.strip().split('.')[0].upper()
                    for path in self.units.get(name, []):
                        if path not in needed:
                            need(path)
        return needed

    @staticmethod
    def trace(names, main, kind, errors, output, start, end):
        """Events in the format of the ACATS 4.2 guide, section 6.2.1."""
        def stamp(t):
            return (t.strftime('%Y-%m-%d %H:%M:%S.') +
                    '%02d' % (t.microsecond // 10000))

        def quoted(text):
            return text.replace('"', "'")

        begin, finish = stamp(start), stamp(end)
        compiled = kind not in ('syntax', 'pending', 'semantic', 'crash')
        rows = []
        for name in names:
            mine = [e for e in errors if e[0] == name and not compiled]
            rows.append(('CSTART', begin, name.upper(), 1, 1, ''))
            for e in mine:
                rows.append(('CERR', begin, name.upper(), e[1], e[2],
                             quoted(e[3])))
            rows.append(('CEND', begin, name.upper(), '', '',
                         'with Errors' if mine else 'OK'))
        rows.append(('BSTART', begin, main, '', '', ''))
        if not compiled:
            rows.append(('BERR', begin, main, '', '', 'Compilation errors'))
        rows.append(('BEND', begin, main, '', '',
                     'OK' if compiled else 'with Errors'))
        m = re.search(r'^---- (\S+) (.*)$', output, re.M)
        if m:
            name = m.group(1)
            rows.append(('EXSTART', begin, name, '', '', quoted(m.group(2))))
            for mark, event in (('*', 'EXFAIL'), ('+', 'EXNA'),
                                ('!', 'EXSACT')):
                for text in re.findall(r'^   ' + re.escape(mark) +
                                       r' \S+ (.*)$', output, re.M):
                    rows.append((event, begin, name, '', '', quoted(text)))
            if kind in ('passed', 'failed', 'n/a', 'special'):
                rows.append(('EXEND', finish, name, '', '', kind))
        return rows


def other_tests(top):
    """The (group, test, files) of all tests in the directory tree top."""
    tests = collections.defaultdict(list)
    for base, dirs, names in os.walk(top):
        dirs.sort()
        for name in sorted(names):
            if SOURCE.search(name) and re.match(r'[A-E]\w{6}', stem(name)):
                tests[stem(name)[:7]].append(os.path.join(base, name))
    return [(base[0] + '-new', base, files)
            for base, files in sorted(tests.items())]


def print_changes(baseline, results):
    """Compare with the results.tsv of an earlier run."""
    with open(baseline, encoding='utf-8') as f:
        old = {}
        for line in f:
            fields = line.rstrip('\n').split('\t')
            old[fields[1]] = (fields[2], fields[3] if len(fields) > 3 else '')
    count = 0
    for r in results:
        before = old.get(r['test'])
        # For a B test the number of errors that are missed matters, too
        if before and (before[0] != r['result'] or
                       r['group'].startswith('B') and
                       before[1] != r['detail']):
            count += 1
            print('%s %s: %s -> %s %s' % (
                'LOST   ' if before[0] == 'passed' else 'CHANGED',
                r['test'], before[0], r['result'], r['detail'][:120]))
    print('%d of %d tests differ from %s' % (
        count, sum(r['test'] in old for r in results), baseline))


def write_results(args, results):
    with open(os.path.join(args.out, 'results.tsv'), 'w',
              encoding='utf-8') as f:
        for r in results:
            f.write('\t'.join((r['group'], r['test'], r['result'],
                               r['detail'])) + '\n')
    if not args.parse:
        with open(os.path.join(args.out, 'trace.csv'), 'w',
                  encoding='latin-1', errors='replace') as f:
            f.write('Event,"Timestamp","Name","Line","Position","Message"\n')
            for r in results:
                for event, time, name, line, col, text in r['trace']:
                    f.write(f'{event},"{time}","{name}",{line},{col},"{text}"\n')


def print_table(results):
    kinds = collections.Counter(r['result'] for r in results)
    groups = collections.defaultdict(collections.Counter)
    for r in results:
        groups[r['group']][r['result']] += 1
    names = sorted(kinds)
    print(' ' * 6 + ''.join('%9s' % n for n in names) + '    total')
    for g in sorted(groups):
        print('%-6s' % g + ''.join('%9d' % groups[g][n] for n in names) +
              '%9d' % sum(groups[g].values()))
    print('total ' + ''.join('%9d' % kinds[n] for n in names) +
          '%9d' % len(results))


def main():
    p = argparse.ArgumentParser(
        description='Run the ACATS with a2xi.',
        epilog='See the comment at the start of this file.')
    p.add_argument('tests', nargs='*',
                   help='directories (C5) or tests (C52005A)')
    p.add_argument('--suite', default=os.environ.get('ACATS_DIR'),
                   help='the ACATS directory (default $ACATS_DIR)')
    p.add_argument('--interp', default=os.path.join(ROOT, 'install/bin/a2xi'))
    p.add_argument('--parse', action='store_true',
                   help='only count syntax errors, file by file')
    p.add_argument('--dialect', choices=['raw', 'lower'],
                   help='parse as .a2x, as distributed or in lower case')
    p.add_argument('--timeout', type=float, default=30,
                   help='seconds for one test (default 30)')
    p.add_argument('--jobs', type=int,
                   default=max(1, (os.cpu_count() or 2) - 2))
    p.add_argument('--expect', help='file listing tests that must pass')
    p.add_argument('--out',
                   help='directory for logs, results.tsv and trace.csv')
    p.add_argument('--sample', type=int, metavar='N',
                   help='run N tests chosen at random, B tests included')
    p.add_argument('--seed', type=int, help='choose the same tests again')
    p.add_argument('--also', action='append', default=[], metavar='DIR',
                   help='run all tests in this directory tree as well')
    p.add_argument('--baseline', metavar='FILE', action='append', default=[],
                   help='results.tsv of an earlier run, to show differences')
    args = p.parse_args()
    if not args.suite or not os.path.isdir(args.suite):
        p.error('say where the ACATS is with --suite or ACATS_DIR')
    if not shutil.which(args.interp):
        p.error('no interpreter ' + args.interp)
    args.interp = os.path.abspath(shutil.which(args.interp))
    if args.out:
        os.makedirs(os.path.join(args.out, 'logs'), exist_ok=True)

    runner = Runner(args)
    wanted = {t.upper() for t in args.tests}
    wanted_tests = {w[:7] for w in wanted if len(w) >= 7}
    jobs = []
    for group, path in sorted(find_dirs(args.suite, ALL_CLASSES).items()):
        if not wanted and not CLASSES.match(group) and not (
                args.sample is not None and group.startswith('b')):
            continue
        group = group.upper()
        tests = collections.defaultdict(list)
        for name in sorted(os.listdir(path)):
            if (SOURCE.search(name) and
                    (not wanted or group in wanted or
                     stem(name)[:7] in wanted_tests)):
                tests[name if args.parse else stem(name)[:7]].append(
                    os.path.join(path, name))
        for base, files in tests.items():
            if args.parse:
                jobs.append((runner.parse, group, files[0]))
            else:
                jobs.append((runner.run, group, base, files))
    if args.sample is not None:
        seed = (args.seed if args.seed is not None
                else random.SystemRandom().randrange(1000000))
        jobs = random.Random(seed).sample(jobs, min(args.sample, len(jobs)))
        print(f'--sample {args.sample} --seed {seed}', flush=True)
    if not args.parse:
        for top in args.also:
            jobs += [(runner.run, *test) for test in other_tests(top)]
    if not jobs:
        p.error('no such tests')

    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        futures = [pool.submit(*job) for job in jobs]
        results = [f.result() for f in futures]

    if args.out:
        write_results(args, results)
    print_table(results)
    for baseline in args.baseline:
        print_changes(baseline, results)

    if args.expect:
        with open(args.expect) as f:
            expected = {line.split('#')[0].strip().upper() for line in f}
        bad = [r for r in results if r['test'].upper() in expected and
               r['result'] != 'passed']
        for r in bad:
            print('REGRESSION %s: %s %s' %
                  (r['test'], r['result'], r['detail']))
        if bad:
            return 1
    return 0


if __name__ == '__main__':
    sys.exit(main())
