#  Reports of features that are not yet standard; see
#  design/ada_issue_status_plan.md.  The flag -ai-status replaces the status
#  in the table, so that the test does not depend on it.
export LC_ALL=C
low="-ai-status AI22-0091-1=proto -ai-status AI22-0134-1=arg"
run() {
  echo "*** a2xi $*"
  a2xi "$@"
  echo "Exit status $?"
}
run uses.adb -ai-status AI22-0091-1=ada22 -ai-status AI22-0134-1=ada22 -run
run uses.adb $low -run
run uses.adb $low -all-ai-uses -run
for level in proto arg ada2y ada22; do
  run uses.adb $low -allow-status $level -run
  run uses.adb $low -require-status $level -run
done
run uses.adb $low -require-status arg -allow-status arg -all-ai-uses -run
other="-ai-status AI22-0036-1=ada2y -ai-status AI22-0059-1=ada2y"
other="$other -ai-status AI22-0136-1=ada2y"
run aspects.adb $other -run
run aspects.adb $other -all-ai-uses -allow-status proto -run
run aspects.adb $other -all-ai-uses -require-status ada22 -run
run no_uses.adb $low -require-status ada22 -run
run no_uses.adb -ai-status AI22-9999-1=proto -run
run no_uses.adb -ai-status AI22-0091-1=draft -run
run no_uses.adb -require-status best -run
