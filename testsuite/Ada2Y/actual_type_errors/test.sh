#  Actual types that do not match the formal type, RM 12.5.1 to 12.5.4.
#  Look for a message for each line that has a comment "ERROR:".
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
