#  Rules for enumeration representation clauses (RM 13.4).  GNAT reports the same lines.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -all-errors -run
  echo "Exit status $?"
done
