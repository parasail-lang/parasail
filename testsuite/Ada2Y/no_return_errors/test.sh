#  Rules for nonreturning subprograms (RM 6.5.1).  GNAT reports the same lines in errors.adb.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -all-errors -run
  echo "Exit status $?"
done
