#  Correct programs: user-defined literals (Ada 2022, 4.2.1).
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
