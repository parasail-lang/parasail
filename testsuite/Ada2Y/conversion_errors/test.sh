#  Illegal type conversions (RM 4.6).  GNAT reports the same lines.
export LC_ALL=C   # for the order of the files
for unit in conversions private_types; do
  echo "*** $unit"
  a2xi $unit.adb -all-errors -run
  echo "Exit status $?"
done
