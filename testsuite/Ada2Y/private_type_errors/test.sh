#  Uses of private types outside their package (RM 7.3), some of them wrong.
export LC_ALL=C   # for the order of the files
for unit in components names operations; do
  echo "*** $unit"
  a2xi $unit.adb -all-errors -run
  echo "Exit status $?"
done
