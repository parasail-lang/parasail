#  Mistakes in overriding and implementing subprograms (RM 3.9.2, 3.9.3, 8.3.1,
#  9.1, 9.4), and in targets of requeue and select statements.
#  Look for a message for each line that has the comment "Wrong".
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
