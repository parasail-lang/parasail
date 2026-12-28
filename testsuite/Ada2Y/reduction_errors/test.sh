#  Errors in reduction expressions (RM 4.5.10).
#  Look for a message for each line that has a comment.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
