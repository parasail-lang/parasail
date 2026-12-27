# Running the ACATS with a2xi

`run_acats.py` runs the Ada Conformity Assessment Test Suite. The suite itself
is not in this repository: get it from http://www.ada-auth.org/acats.html,
unpack it anywhere, and name the directory with `--suite` or `$ACATS_DIR`.

```bash
export ACATS_DIR=../ACATS_42

# Run every executable test, keeping the logs
python3 testsuite/ACATS/run_acats.py --out /tmp/acats

# One directory, or one test
python3 testsuite/ACATS/run_acats.py C5
python3 testsuite/ACATS/run_acats.py --out /tmp/acats C55B03A

# Only parse each file
python3 testsuite/ACATS/run_acats.py --parse

# Exit with status 1 if a test that used to pass no longer does
python3 testsuite/ACATS/run_acats.py --expect testsuite/ACATS/expected_pass_42.txt
```

A full run takes long, so it is meant for the end of a major task. After each
step, run a random sample, B tests included, and all tests of `ACATS_2Y`:

```bash
python3 testsuite/ACATS/run_acats.py --sample 250 \
    --also ~/Documents/AdaRapGroup/ACATS_2Y \
    --baseline /tmp/acats/results.tsv --out /tmp/sample
```

It prints the seed, which chooses the same tests again (`--seed`), and the
tests with another result than in the full run that `--baseline` names. Tests
that are not in that file, such as new ones, are not compared.

The results are explained at the start of the script. `pending` means that
every message was "Not yet supported: ...", so the parser understood the file.

With `--out DIR`:

* `DIR/results.tsv` has one line per test: directory, test, result, first error
* `DIR/logs/` has the output of each test
* `DIR/trace.csv` is an event trace for the ACATS 4.2 grading tools (not yet
  tried with them)

`expected_pass_26.txt` and `expected_pass_42.txt` list the tests that pass now.
`expected_pass_42_b.txt` does the same for B tests.
Only 4.2 is used now. 2.6 is redundant with it, and its list is as of 2026-12-26.
Add to them as more tests pass. Do not remove a test to hide a regression.

Some tests are intermittent, with any version: C93005A, C93005C, C93005E, C93005F,
C954010, C954016, C954017, C980001, CXD2008, CE3905B, C39008C and CXD4010. Others,
above all those of tasks, exceed the time limit if the computer is busy. CXA5021 of ACATS_2Y needs
about 30 seconds even alone. Repeat such a test alone before you look for a cause.

The runner uses the `Report` and other support units of the suite. The directory
`support` has a simple `Report` for the tests in `testsuite/Ada202x`.

B tests must be rejected, with an error on each line marked `ERROR` and on no
other. They are only run if named, by test or by directory (`B2`, `BC` ...):

```bash
python3 testsuite/ACATS/run_acats.py --out /tmp/acats B2 B3 B4 B5
```

`missed` means that some of the errors were reported, `extra` that there was
an error on another line, and `nothing` that the program was accepted.

About 50 tests of address clauses (CD50*) are expected to fail: `a2xi` accepts
the clauses, but they have no effect.

Limits: L tests are not graded; `.TST` tests,
which need macro substitution, are not run; and foreign-language files that go
with some CXB tests are ignored.
