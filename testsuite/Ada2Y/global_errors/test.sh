#  Mistakes in Global aspects (Ada 2022, 6.1.2).
#  Look for a message for each line that has the comment ERROR.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
