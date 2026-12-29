#  Correct programs: Overlaps_Storage and Has_Same_Storage (13.3).
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
