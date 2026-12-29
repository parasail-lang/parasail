#  Mistakes in the use of Conflict_Check_Policy and Parallel_Calls.
#  Look for a message for each line that has a comment.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -allow-status ada2y -run
  echo "Exit status $?"
done
