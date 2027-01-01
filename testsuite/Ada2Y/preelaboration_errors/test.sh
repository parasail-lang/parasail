#  Errors in preelaborated and pure units (RM 10.2.1)
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -all-errors < /dev/null 2>&1 | grep "Error:\|errors found"
done
