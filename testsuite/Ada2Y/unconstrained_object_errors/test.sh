#  Mistakes with indefinite subtypes, and the reports of AI22-0148-3.
#  Look for a message for each line that has a comment "ERROR:".
export LC_ALL=C   # for the order of the files
run() {
  echo "*** a2xi $*"
  a2xi -ai-status AI22-0148-3=arg "$@" -run
  echo "Exit status $?"
}
for unit in aspect_*.adb formal_*.adb indefinite*.adb part_mistakes.adb match_mistakes.adb; do
  run $unit -all-errors -allow-status arg
done
run uses.adb
run uses.adb -all-ai-uses
run uses.adb -require-status ada22
run more_uses.adb -all-ai-uses
run more_uses.adb -all-ai-uses -require-status ada22
run more_uses.adb -all-ai-uses -require-status arg
run more_uses.adb -all-ai-uses -allow-status arg
