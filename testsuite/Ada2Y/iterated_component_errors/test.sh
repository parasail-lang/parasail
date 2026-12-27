#  Mistakes in iterated components (Ada 2022, 4.3.3).
#  Look for a message for each line that has a comment.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
