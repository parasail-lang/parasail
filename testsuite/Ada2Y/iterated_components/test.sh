#  Correct programs: iterated components of arrays (Ada 2022, 4.3.3).
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
