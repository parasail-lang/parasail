#  Subtype predicates (Ada 2012, 3.2.4)
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run 2>&1
done
