#  Correct programs: atomic operations (Ada 2022, C.6.1 to C.6.5).
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
