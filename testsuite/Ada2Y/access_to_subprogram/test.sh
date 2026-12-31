#  Access-to-subprogram values, and subprograms of library packages
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
done
