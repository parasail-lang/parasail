#!/usr/bin/env python3
"""compiled.py [-j jobs] [-O n] [-n times] [topic ...]: compare compiled code with the interpreter.

Compile each correct strict Ada program of testsuite/Ada2Y and ada_examples
with bin/a2xc.csh, and compare its output with that of the interpreter.
With -n 20 each compiled program is run 20 times, to find errors that depend
on the order in which threads are executed.
First compile the library: bin/a2xc.csh -O2 -b1.
See design/ada_compiler_plan.md.
"""
import argparse
import collections
import glob
import os
import re
import shutil
import subprocess
import tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))


def run(command, cwd, limit):
    """Return the exit status (or 'time limit') and the output"""
    try:
        r = subprocess.run(command, cwd=cwd, stdin=subprocess.DEVNULL,
                           stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                           timeout=limit)
        return r.returncode, r.stdout.decode(errors='replace')
    except subprocess.TimeoutExpired:
        return 'time limit', ''


def is_main(name):
    """Does the file hold a library-level procedure without parameters?"""
    text = re.sub(r'--.*', '', open(name, errors='replace').read())
    return (re.search(r'^procedure\s+\w+\s+is\b', text, re.M | re.I)
            and not re.search(r'^\s*separate\b', text, re.M | re.I))


def compare(job):
    top, source, optim, times = job
    base = os.path.basename(source)
    label = os.path.basename(os.path.dirname(source)) + '/' + base
    work = os.path.join(top, label)
    os.makedirs(work)
    for f in glob.glob(os.path.dirname(source) + '/*'):
        if os.path.isfile(f):
            shutil.copy(f, work)
    lib = ROOT + '/lib/'
    status, expected = run(
        [ROOT + '/build/bin/ada202x_main', lib + 'aaa.a2i', '-I',
         lib + 'ada_rts', base, '-run'], work, 60)
    if status != 0:
        return label, 'skipped', 'exit status %s with the interpreter' % status
    #  Here the warnings are in the output; those of the compiler are in "log"
    expected = re.sub(r'.*: (Warning|Info): .*\n', '', expected)
    status, log = run([ROOT + '/bin/a2xc.csh', '-A', '-O' + optim, '-o',
                       work + '/x.exe', base], work, 600)
    if status != 0:
        return label, 'not compiled', log.strip()[-300:]
    for count in range(1, times + 1):
        status, actual = run([work + '/x.exe'], work, 90)
        if status != 0 or actual.strip() != expected.strip():
            break
    else:
        return label, 'same', ''
    a, e = actual.strip().split('\n'), expected.strip().split('\n')
    i = next((i for i, (x, y) in enumerate(zip(a, e)) if x != y),
             min(len(a), len(e)))
    return label, 'different', 'run %d, status %s, line %d: %s' % (
        count, status, i + 1, a[i] if i < len(a) else '<end>')


def main():
    parser = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    parser.add_argument('-j', type=int, default=4, help='number of jobs')
    parser.add_argument('-O', default='2', help='optimization level')
    parser.add_argument('-n', type=int, default=1,
                        help='how often to run each program')
    parser.add_argument('topics', nargs='*')
    args = parser.parse_args()
    sources = sorted(glob.glob(ROOT + '/testsuite/Ada2Y/*/*.adb')
                     + glob.glob(ROOT + '/ada_examples/*.adb'))
    with tempfile.TemporaryDirectory() as top:
        jobs = [(top, s, args.O, args.n) for s in sources
                if os.path.basename(os.path.dirname(s)) != 'tmp' and is_main(s)
                and (not args.topics
                     or os.path.basename(os.path.dirname(s)) in args.topics)]
        with ThreadPoolExecutor(args.j) as pool:
            results = list(pool.map(compare, jobs))
    for label, kind, detail in results:
        if kind not in ('same', 'skipped'):
            print('%-14s%s: %s' % (kind, label, detail))
    print(dict(collections.Counter(kind for _, kind, _ in results)))


if __name__ == '__main__':
    main()
