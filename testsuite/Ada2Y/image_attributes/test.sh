#  Correct programs: image attributes and text buffers (RM 4.10, A.4.12).
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  [ $unit = shapes.adb ] && continue   # needed by composites.adb
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
