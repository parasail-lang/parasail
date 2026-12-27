#  Mistakes concerning subtype predicates and choices
#  Mistakes concerning subtype predicates and choices
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
