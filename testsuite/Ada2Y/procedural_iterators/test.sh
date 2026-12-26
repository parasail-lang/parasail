#  Correct programs: loops with procedural iterators (Ada 2022, 5.5.3).
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
