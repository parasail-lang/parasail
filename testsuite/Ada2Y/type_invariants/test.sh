#  Type invariants (Ada 2012, 7.3.2)
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run 2>&1
done
