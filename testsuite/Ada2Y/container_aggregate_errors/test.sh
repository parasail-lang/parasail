#  Deliberate mistakes in container aggregates (Ada 2022, 4.3.5).
#  Deliberate mistakes in container aggregates (Ada 2022, 4.3.5).
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -allow-status ada2y -run
  echo "Exit status $?"
done
