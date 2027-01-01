#  Class-wide expressions where a specific type is expected (RM 3.9.2, 4.5.7).  GNAT reports the same lines.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -all-errors -run
  echo "Exit status $?"
done
