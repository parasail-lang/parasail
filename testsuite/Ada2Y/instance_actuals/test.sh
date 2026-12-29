#  Operators and literals as actual parameters of instances.
export LC_ALL=C   # for the order of the files
for unit in literals operators ranges; do
  echo "*** $unit"
  a2xi $unit.adb -run
  echo "Exit status $?"
done
