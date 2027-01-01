#  Rules for static expression functions and named numbers (RM 6.8, 3.3.2).  GNAT reports the same lines, and one more (errors.adb, F_14).
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -all-errors -run
  echo "Exit status $?"
done
