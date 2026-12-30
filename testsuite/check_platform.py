#!/usr/bin/env python3
"""Build and test everything on another machine, and write one short report.

    python3 testsuite/check_platform.py             # everything
    python3 testsuite/check_platform.py --quick     # without the long comparison
    python3 testsuite/check_platform.py --from compiler      # go on from a stage

The stages are
    tools     look for the programs and libraries that are needed
    build     build the five interpreters
    suites    run the tests of the five languages
    compiler  compile the libraries and the compiler for strict Ada (a2xc.csh)
    programs  compile, link and run a few programs, and one step at a time if
              that fails
    compiled  compare all compiled programs with the interpreter (compiled.py)
    acats     only with --acats DIR: a random sample of the ACATS

The sources are copied first, to <root>-check unless --work says otherwise, and
nothing outside that directory is changed, except for scratch files in /tmp.
Nothing is sent anywhere.  The report is <work>/report.txt; the complete
output of each step is in <work>/logs.  The report has no user or host names, and
the paths of the home and work directories are replaced, but read it before you
pass it on.
"""
import argparse
import os
import platform
import random
import re
import shutil
import signal
import subprocess
import sys
import time
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
STAGES = ['tools', 'build', 'suites', 'compiler', 'programs', 'compiled', 'acats']
LANGUAGES = {  # name: (make target, main program, installed name)
    'ParaSail': ('build', 'parasail_main', 'psli'),
    'Ada2Y': ('build_ada202x', 'ada202x_main', 'a2xi'),
    'Ada202x': ('build_ada202x', 'ada202x_main', 'a2xi'),
    'Sparkel': ('build_sparkel', 'sparkel_main', 'skli'),
    'Javallel': ('build_javallel', 'javallel_main', 'jlli'),
    'Parython': ('build_parython', 'parython_main', 'pryi'),
}
#  Tests that fail on macOS, too (2026-12-29)
KNOWN = {
    'ParaSail':
        'cond_exprs core_file core_io fifo_queue fifo_queue_con '
        'functional_list htmlize memoizing tictactoe units',
    'Ada202x':
        'core_aa_tree core_array core_atomic core_basic_array '
        'core_basic_map core_countable_set core_enum core_enum_with_rep '
        'core_file core_fixed core_float core_interval core_map '
        'core_ordered_set core_real core_set core_vector core_zstring '
        'core_zvector invert_params invert_result make_patch_file '
        'show_cond_val_nesting',
    'Sparkel':
        'core_real hippo_game parse_tree2',
}
#  Tests whose output depends on the order in which threads are executed
UNSTABLE = {
    'ParaSail': 'for_loop for_loop_con dp_with_colons dgraph div_con',
    'Ada202x': 'simp_loop for_loop standard_pkg',
    'Sparkel': 'simp_loop core_clock for_loop',
    'Parython': 'core_clock for_loop parse_tree',
}
#  Compiled code has no stack check yet (see design/ada_compiler_plan.md)
KNOWN_PROGRAMS = ['recursion']
KNOWN_COMPILED = ['tasks/overflow_with_task.adb',
                  'user_defined_literal_errors/aspects.adb']

PROGRAMS = {
    'hello': ('''with Ada.Text_IO;
procedure Hello is
begin
   Ada.Text_IO.Put_Line ("hello");
end Hello;
''', 'hello'),
    'raises': ('''with Ada.Text_IO; use Ada.Text_IO;
procedure Raises is
   --  Exceptions of the program, of a check and of the run-time pass frames
   --  of compiled code
   Oops : exception;
   function Id (I : Integer) return Integer is (I);
   procedure P (I : Integer) is
      A : array (1 .. 3) of Integer := (1, 2, 3);
      S : String := Integer'Image (I);
   begin
      if I = 1 then raise Oops with "one"; end if;
      A (Id (I)) := I / Id (I - 5);
      Put_Line (S & Integer'Image (Integer'Value ("x")));
   end P;
begin
   for I in 1 .. 5 loop
      begin
         P (I);
      exception
         when Oops => Put_Line ("Oops");
         when Constraint_Error => Put_Line ("Constraint_Error" & I'Image);
      end;
   end loop;
end Raises;
''', 'Oops|Constraint_Error 2|Constraint_Error 3|Constraint_Error 4'
     '|Constraint_Error 5'),
    'finalizes': ('''with Ada.Finalization; with Ada.Text_IO; use Ada.Text_IO;
procedure Finalizes is
   package P is
      type T is new Ada.Finalization.Controlled with record N : Integer; end record;
      procedure Finalize (X : in out T);
   end P;
   package body P is
      procedure Finalize (X : in out T) is
      begin
         Put_Line ("Finalize" & X.N'Image);
      end Finalize;
   end P;
   procedure Q (I : Integer) is
      A : P.T := (Ada.Finalization.Controlled with N => I);
   begin
      if I > 0 then Q (I - 1); end if;
      raise Program_Error;
   end Q;
begin
   Q (2);
exception
   when Program_Error => Put_Line ("handled");
end Finalizes;
''', 'Finalize 0|Finalize 1|Finalize 2|handled'),
    'tasks': ('''with Ada.Text_IO; use Ada.Text_IO;
procedure Tasks is
   protected Sum is
      procedure Add (I : Integer);
      function Get return Integer;
   private
      S : Integer := 0;
   end Sum;
   protected body Sum is
      procedure Add (I : Integer) is begin S := S + I; end Add;
      function Get return Integer is (S);
   end Sum;
   task type W is entry Start (N : Integer); end W;
   task body W is
      K : Integer;
   begin
      accept Start (N : Integer) do K := N; end Start;
      Sum.Add (K);
      raise Constraint_Error;
   exception
      when Constraint_Error => Sum.Add (100);
   end W;
begin
   declare
      A : array (1 .. 10) of W;
   begin
      for I in A'Range loop A (I).Start (I); end loop;
   end;
   Put_Line (Sum.Get'Image);
end Tasks;
''', '1055'),
    'recursion': ('''with Ada.Text_IO; use Ada.Text_IO;
procedure Recursion is
   --  Endless recursion in the interpreter or in compiled code
   function F (I : Integer) return Integer is (if I < 0 then 0 else F (I + 1) + 1);
begin
   Put_Line (F (1)'Image);
exception
   when Storage_Error => Put_Line ("Storage_Error");
end Recursion;
''', 'Storage_Error'),
}


class Report:
    """What is printed and written to report.txt"""

    def __init__(self, work, append):
        self.work = work
        self.file = open(work + '/report.txt', 'a' if append else 'w')

    def clean(self, text):
        for path, name in ((self.work, '$WORK'), (ROOT, '$ROOT'),
                           (os.path.expanduser('~'), '~')):
            text = text.replace(path, name)
        for word in {os.environ.get('USER', ''), platform.node(),
                     platform.node().split('.')[0]}:
            if len(word) > 2:
                text = re.sub(r'\b%s\b' % re.escape(word), 'xxx', text)
        return text

    def __call__(self, text=''):
        text = self.clean(text)
        print(text, flush=True)
        self.file.write(text + '\n')
        self.file.flush()

    def title(self, text):
        self('\n=== %s   (%s)' % (text, time.strftime('%H:%M')))


def run(command, cwd, log=None, limit=3600, env=None):
    """Return the exit status, or 'time limit', and the output.  All
    processes that were started are ended when the time is up."""
    p = subprocess.Popen(command, cwd=cwd, stdin=subprocess.DEVNULL, env=env,
                         stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                         start_new_session=True)
    try:
        out, _ = p.communicate(timeout=limit)
        status = p.returncode
    except subprocess.TimeoutExpired:
        os.killpg(p.pid, signal.SIGKILL)
        out, _ = p.communicate()
        status = 'time limit'
    except KeyboardInterrupt:
        os.killpg(p.pid, signal.SIGKILL)
        raise
    text = out.decode(errors='replace')
    if log:
        with open(log, 'w') as f:
            f.write(' '.join(command) + '\n' + text)
    return status, text


def first_errors(text, count=25):
    lines = [x for x in text.split('\n')
             if re.search(r'error|undefined|cannot find|not found|relocation'
                          r'|No such file|Segmentation|Killed|\*\*\*', x, re.I)
             and not re.match(r'\s*\[Ada\]|gnatmake|gcc |gprbuild ', x)]
    return lines[:count] or text.strip().split('\n')[-count:]


# ---------------------------------------------------------------- stages

def copy_sources(work):
    """Copy the sources, without anything that was built on another machine"""
    built = re.compile(
        r'^(\.git|\.claude|install|build/(bin|obj|slow_obj|fast_obj)'
        r'|[a-z0-9_]*parser/(gen|build/(bin|ayacc|aflex))'
        r'|semantics/psc-link_names\.ads|interpreter/psc-interpreter-locks\.ad[sb]'
        r'|gtk_libs|testsuite/[^/]*/(tmp[^/]*|runtests\..*|(aaa|reflection)\.[^/]*))$'
        r'|\.(o|ll|s|lst|exe|ali|log|verbose)$|/errors\.err$|/\.DS_Store$')
    for top, dirs, files in os.walk(ROOT):
        rel = os.path.relpath(top, ROOT)
        rel = '' if rel == '.' else rel + '/'
        dirs[:] = [d for d in dirs if not built.search(rel + d)
                   and os.path.join(top, d) != work
                   and not os.path.islink(os.path.join(top, d))]
        os.makedirs(os.path.join(work, rel), exist_ok=True)
        for f in files:
            if not built.search(rel + f):
                shutil.copy2(os.path.join(top, f), os.path.join(work, rel, f),
                             follow_symlinks=False)


def tools(o, say):
    say.title('Tools')
    say('%s %s, %d processors' % (platform.system(), platform.machine(),
                                  os.cpu_count()))
    if os.path.exists('/etc/os-release'):
        m = re.search(r'PRETTY_NAME="?([^"\n]*)', open('/etc/os-release').read())
        say(m.group(1) if m else '')
    say('libc %s, python %s' % (' '.join(platform.libc_ver()),
                                platform.python_version()))
    _, text = run(['bash', '-c', 'ulimit -s; free -g 2>/dev/null | sed -n 2p;'
                   'git -C "%s" log -1 --format="commit %%h %%s" 2>/dev/null'
                   % ROOT], ROOT)
    say('stack limit (KB), memory (GB), commit:\n' + text.strip())
    missing = []
    for name, args in (('gnatmake', '--version'), ('gprbuild', '--version'),
                       ('gcc', '--version'), ('make', '--version'),
                       ('tcsh', '--version'), ('ld', '--version'),
                       ('llc', '--version')):
        path = shutil.which(name)
        if path:
            _, text = run([name, args], ROOT)
            lines = [x.strip() for x in text.split('\n')
                     if re.search(r'\d+\.\d+', x)] or ['?']
            say('%-9s %s' % (name, lines[0]))
        else:
            missing.append(name)
            say('%-9s NOT FOUND' % name)
    if not os.path.exists('/bin/tcsh'):
        say('/bin/tcsh does not exist; the scripts name it in their first line')
        missing.append('/bin/tcsh')
    _, text = run(['gcc', '-v'], ROOT) if shutil.which('gcc') else (0, '')
    say('position-independent executables by default: %s'
        % ('yes' if '--enable-default-pie' in text else 'no'))
    #  The libraries that the project files name
    d = o.work + '/logs/link'
    os.makedirs(d, exist_ok=True)
    with open(d + '/t.c', 'w') as f:
        f.write('int main (void) { return 0; }\n')
    for lib in ('readline', 'termcap', 'atomic'):
        if shutil.which('gcc'):
            status, _ = run(['gcc', 't.c', '-l' + lib, '-o', 't'], d)
            say('lib%-6s  %s' % (lib, 'ok' if status == 0 else 'NOT FOUND'))
            if status != 0:
                missing.append('lib' + lib)
    if missing:
        say('\nMissing: ' + ' '.join(missing))
        say('Debian, Ubuntu: apt install gnat gprbuild make tcsh llvm '
            'libreadline-dev libncurses-dev')
        say('Fedora: dnf install gcc-gnat gprbuild make tcsh llvm '
            'readline-devel ncurses-devel libatomic')
    needed = [m for m in missing if m not in ('llc', 'libatomic')]
    return not needed


def build(o, say):
    say.title('Build')
    ok = True
    gprbuild = 'GPRBUILD=gprbuild -p -k -j%d' % o.jobs
    targets = ['config']
    for target, _, _ in LANGUAGES.values():
        if target not in targets:
            targets.append(target)
    for target in targets:
        start = time.time()
        log = o.work + '/logs/build_%s.log' % target
        status, text = run(['make', target, 'DEBUG=off', gprbuild], o.work,
                           log, 7200)
        say('%-16s %s, %d s' % (target, 'ok' if status == 0
                                else 'FAILED (%s)' % status, time.time() - start))
        warnings = len(re.findall(r'warning:', text))
        if warnings:
            say('%-16s %d warnings' % ('', warnings))
        if status != 0:
            ok = False
            say('\n'.join('    ' + x[:200] for x in first_errors(text)))
            if target == 'config':
                break
    run(['make', 'local-install'], o.work, o.work + '/logs/install.log')
    return ok


def one_test(job):
    """Run a test of a language as testsuite/support/runtests.sh does, but in a
    directory of its own, and with a time limit"""
    o, language, name, limit = job
    here = o.work + '/testsuite/' + language
    tmp = here + '/tmp_' + name
    shutil.rmtree(tmp, ignore_errors=True)
    shutil.copytree(here + '/' + name, tmp, symlinks=True)
    env = dict(os.environ, PATH=o.work + '/install/bin:' + os.environ['PATH'],
               TERM='dumb')
    start = time.time()
    status, text = run(['bash', '-c', 'source ./test.sh'], tmp, None, limit, env)
    lines = [x for x in text.split('\n')
             if not re.match('ld:|Installing|object file', x)]
    with open(tmp + '/tmp.out', 'w') as f:
        f.write('\n'.join(lines))
    expected = tmp + '/test.out'
    if not os.path.exists(expected):
        open(expected, 'w').close()
    differ, diff = run(['diff', '-B', '-w', '-u', expected, tmp + '/tmp.out'], tmp)
    if status == 'time limit':
        result = 'time limit'
    else:
        result = 'passed' if differ == 0 else 'failed'
    if result == 'passed':
        shutil.rmtree(tmp, ignore_errors=True)
    return name, result, diff, time.time() - start


def suites(o, say):
    say.title('Test suites (interpreter)')
    links = {
        'ParaSail': ['lib/aaa.psi', 'lib/reflection.psi', 'lib/reflection.psl'],
        'Sparkel': ['sparkel_examples/aaa.ski'], 'Ada202x': ['lib/aaa.a2i'],
        'Ada2Y': ['lib/aaa.a2i'], 'Parython': ['parython_examples/aaa.pri'],
        'Javallel': ['javallel_examples/aaa.jli']}
    ok = True
    for language, (_, _, tool) in LANGUAGES.items():
        here = o.work + '/testsuite/' + language
        if not os.path.exists(o.work + '/install/bin/' + tool):
            say('%-9s not run, since %s was not built' % (language, tool))
            ok = False
            continue
        for f in links[language]:
            link = here + '/' + os.path.basename(f)
            if not os.path.lexists(link):
                os.symlink('../../' + f, link)
        names = sorted(d for d in os.listdir(here)
                       if os.path.exists(here + '/%s/test.sh' % d)
                       and not d.startswith('tmp'))
        skipped = [d for d in names if os.path.exists(here + '/%s/test.opt' % d)
                   and re.search(r'^all\s+skip', open(
                       here + '/%s/test.opt' % d).read(), re.I | re.M)]
        names = [d for d in names if d not in skipped]
        #  The interpreters use several threads each
        with ThreadPoolExecutor(max(1, o.jobs // 3)) as pool:
            results = list(pool.map(one_test, [(o, language, n, 400)
                                               for n in names]))
        bad = [r for r in results if r[1] != 'passed']
        #  Repeat those that failed, one at a time
        again = [one_test((o, language, r[0], 400)) for r in bad]
        known = KNOWN.get(language, '').split()
        unstable = UNSTABLE.get(language, '').split()
        new = [r for r in again if r[1] != 'passed'
               and r[0] not in known and r[0] not in unstable]
        say('%-9s %3d tests, %d passed, %d known failures, %d unstable, %d NEW'
            % (language, len(names),
               len(names) - len([r for r in again if r[1] != 'passed']),
               len([r for r in again if r[1] != 'passed' and r[0] in known]),
               len([r for r in again if r[1] != 'passed' and r[0] in unstable
                    and r[0] not in known]), len(new)))
        second = [r[0] for r in again if r[1] == 'passed']
        if second:
            say('          passed only when repeated: ' + ' '.join(second))
        unexpected = [d for d in known if d in names
                      and d not in [r[0] for r in again if r[1] != 'passed']]
        if unexpected:
            say('          fail on macOS, but pass here: ' + ' '.join(unexpected))
        if o.list_failures:
            say('          all failures: ' + ' '.join(
                r[0] for r in again if r[1] != 'passed'))
        with open(o.work + '/logs/suite_%s.log' % language, 'w') as f:
            for name, result, diff, _ in again:
                f.write('************ %s: %s\n%s\n' % (name, result, diff))
        for name, result, diff, seconds in new:
            ok = False
            say('  --- %s: %s (%d s)' % (name, result, seconds))
            for line in [x for x in diff.split('\n')[2:]
                         if x[:1] in '+-'][:o.lines]:
                say('      ' + line[:160])
    return ok


def compiler(o, say):
    say.title('Compiler for strict Ada')
    if not shutil.which('llc'):
        say('not built: llc was not found')
        return False
    if not os.path.exists(o.work + '/build/bin/ada202x_main'):
        say('not built: there is no interpreter')
        return False
    ok = True
    for flag, what in (('-b1', 'libraries'), ('-b2', 'compiler')):
        start = time.time()
        status, text = run([o.work + '/bin/a2xc.csh', '-i', '-O2', flag], o.work,
                           o.work + '/logs/compiler%s.log' % flag, 7200)
        say('%-10s %s, %d s' % (what, 'ok' if status == 0
                                else 'FAILED (%s)' % status, time.time() - start))
        if status != 0:
            ok = False
            say('\n'.join('    ' + x[:200] for x in first_errors(text)))
            break
    return ok


def programs(o, say):
    say.title('A few compiled programs')
    ok = True
    for name, (source, expected) in PROGRAMS.items():
        d = o.work + '/logs/' + name
        shutil.rmtree(d, ignore_errors=True)
        os.makedirs(d)
        with open(d + '/%s.adb' % name, 'w') as f:
            f.write(source)
        _, text = run([o.work + '/build/bin/ada202x_main', o.work + '/lib/aaa.a2i',
                       '-I', o.work + '/lib/ada_rts', name + '.adb', '-run'],
                      d, d + '/interpreted.log', 120)
        good = '|'.join(x.strip() for x in text.strip().split('\n')
                        if x.strip()) == expected
        say('%-10s interpreted: %s' % (name, 'ok' if good else 'WRONG'))
        if not good:
            ok = False
            say('\n'.join('    ' + x[:160] for x in text.split('\n')[-12:]))
        status, text = run([o.work + '/bin/a2xc.csh', '-O2', '-o', name + '.exe',
                            name + '.adb'], d, d + '/compile.log', 900)
        if status != 0 or not os.path.exists(d + '/%s.exe' % name):
            ok = False
            say('%-10s NOT COMPILED (%s)' % (name, status))
            say('\n'.join('    ' + x[:240] for x in first_errors(text)))
            continue
        status, text = run([d + '/%s.exe' % name], d, d + '/run.log', 60)
        good = status == 0 and '|'.join(
            x.strip() for x in text.strip().split('\n') if x.strip()) == expected
        say('%-10s compiled: %s' % (name, 'ok' if good
                                    else 'WRONG, status %s' % status)
            + ('   (known)' if not good and name in KNOWN_PROGRAMS else ''))
        if not good and name not in KNOWN_PROGRAMS:
            ok = False
            say('\n'.join('    ' + x[:160] for x in text.split('\n')[-12:]))
    return ok


def compiled(o, say):
    say.title('Compiled programs compared with the interpreter')
    if o.quick:
        say('left out (--quick)')
        return True
    jobs = max(1, min(8, o.jobs // 2))
    ok = True
    for script, args in (('compiled.py', ['-j', str(jobs)]), ('descriptors.py', [])):
        status, text = run([sys.executable, o.work + '/testsuite/Ada2Y/' + script]
                           + args, o.work, o.work + '/logs/%s.log' % script, 14400)
        if status != 0:
            ok = False
            say('%s: status %s' % (script, status))
        lines = text.strip().split('\n')
        for x in lines[-60:]:
            if any(k in x for k in KNOWN_COMPILED):
                x += '   (known)'
            elif re.match('different|not compiled', x):
                ok = False
            say(x[:300])
    return ok


def acats(o, say):
    if not o.acats:
        return True
    say.title('ACATS')
    root = o.work + '/testsuite/ACATS/'
    names = [x.split()[0] for x in open(root + 'expected_pass_42.txt')
             if x.strip() and not x.startswith('#')]
    names = sorted(random.Random(o.seed).sample(names, min(o.sample, len(names))))
    say('%d tests that pass on macOS, seed %d' % (len(names), o.seed))
    out = o.work + '/logs/acats'
    shutil.rmtree(out, ignore_errors=True)
    run([sys.executable, root + 'run_acats.py', '--suite',
         os.path.abspath(o.acats), '--interp', o.work + '/install/bin/a2xi',
         '--jobs', str(max(1, o.jobs // 3)), '--timeout', '60', '--out', out]
        + names, o.work, o.work + '/logs/acats.log', 14400)
    if not os.path.exists(out + '/results.tsv'):
        say('There are no results; see logs/acats.log')
        return False
    bad = [x.rstrip('\n') for x in open(out + '/results.tsv')
           if '\tpassed' not in x and re.match(r'\S+\t[A-Z]', x)]
    say('%d did not pass' % len(bad))
    for x in bad[:40]:
        say('  ' + x[:200])
    return not bad


# ---------------------------------------------------------------- main

def main():
    p = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument('--work', default=ROOT + '-check',
                   help='directory for the copy and the results')
    p.add_argument('--jobs', type=int, default=max(1, min(16, os.cpu_count() or 1)))
    p.add_argument('--quick', action='store_true',
                   help='leave out the stage "compiled"')
    p.add_argument('--from', dest='first', choices=STAGES, default='tools',
                   help='go on from this stage, with the copy that exists')
    p.add_argument('--only', choices=STAGES, help='only this stage')
    p.add_argument('--acats', help='directory of ACATS 4.2')
    p.add_argument('--sample', type=int, default=300, help='how many of its tests')
    p.add_argument('--seed', type=int, default=1)
    p.add_argument('--lines', type=int, default=12,
                   help='how many lines to report for each failure')
    p.add_argument('--list-failures', action='store_true',
                   help='list the known failures of the suites, too')
    o = p.parse_args()
    o.work = os.path.abspath(o.work)
    marker = o.work + '/logs/made_by_check_platform'
    going_on = o.first != 'tools' or o.only not in (None, 'tools')
    if going_on and not os.path.exists(marker):
        p.error('%s was not made by this script; start without --from and --only'
                % o.work)
    if not going_on:
        if os.path.isdir(o.work) and os.listdir(o.work) and not os.path.exists(marker):
            p.error('%s has other files; name another directory with --work'
                    % o.work)
        shutil.rmtree(o.work, ignore_errors=True)
        copy_sources(o.work)
        os.makedirs(o.work + '/logs')
        open(marker, 'w').close()

    #  Some distributions have only llc-18 and the like
    if not shutil.which('llc'):
        found = [(int(m.group(1)), os.path.join(d, f))
                 for d in os.environ['PATH'].split(':') if os.path.isdir(d)
                 for f in os.listdir(d) for m in [re.match(r'llc-(\d+)$', f)] if m]
        if found:
            os.makedirs(o.work + '/logs/bin', exist_ok=True)
            link = o.work + '/logs/bin/llc'
            if not os.path.lexists(link):
                os.symlink(max(found)[1], link)
            os.environ['PATH'] = o.work + '/logs/bin:' + os.environ['PATH']
    os.environ['LC_ALL'] = 'C.UTF-8' if platform.system() == 'Linux' else 'en_US.UTF-8'

    say = Report(o.work, going_on)
    todo = [o.only] if o.only else STAGES[STAGES.index(o.first):]
    results = {}
    for stage in todo:
        if stage == 'acats' and not o.acats:
            continue
        results[stage] = globals()[stage](o, say)
        if stage == 'tools' and not results[stage]:
            say('Install what is missing first.')
            break
        if stage == 'compiler' and not results[stage]:
            break
    say.title('Summary')
    for stage, ok in results.items():
        say('%-9s %s' % (stage, 'ok' if ok else 'PROBLEMS'))
    print('\nThe report is %s/report.txt' % o.work)
    sys.exit(0 if all(results.values()) else 1)


if __name__ == '__main__':
    main()
