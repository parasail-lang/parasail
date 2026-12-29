#  Correct programs with private types, which print the same with GNAT.
export LC_ALL=C   # for the order of the files
for unit in children uses views; do
  echo "*** $unit"
  a2xi $unit.adb -run
  echo "Exit status $?"
done
