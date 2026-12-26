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

The results are explained at the start of the script. `pending` means that
every message was "Not yet supported: ...", so the parser understood the file.

With `--out DIR`:

* `DIR/results.tsv` has one line per test: directory, test, result, first error
* `DIR/logs/` has the output of each test
* `DIR/trace.csv` is an event trace for the ACATS 4.2 grading tools (not yet
  tried with them)

`expected_pass_26.txt` and `expected_pass_42.txt` list the tests that pass now.
4.2 is the main list since phase 3 of `design/ada_rts_plan.md`; 2.6 is kept as a
second check.
Add to them as more tests pass. Do not remove a test to hide a regression.

The runner uses the `Report` and other support units of the suite. The directory
`support` has a simple `Report` for the tests in `testsuite/Ada202x`.

Limits: B and L tests, which must be rejected, are not graded; `.TST` tests,
which need macro substitution, are not run; and foreign-language files that go
with some CXB tests are ignored.
