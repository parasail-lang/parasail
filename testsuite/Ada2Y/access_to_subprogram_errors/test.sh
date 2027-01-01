#  Mistakes in the use of access-to-subprogram types (RM 3.10, 3.10.2, 4.6).
#  Look for a message for each line that has a comment.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
