#  Rules for the small and the delta (RM 3.5.9, 3.5.10).  GNAT reports the same lines.
export LC_ALL=C   # for the order of the files
for unit in owners small; do
  echo "*** $unit"
  a2xi $unit.adb -all-errors -run
  echo "Exit status $?"
done
