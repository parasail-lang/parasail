#  Aspects that are not known or have no effect (RM 13.1.1, 13.12.1)
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
echo "*** unknown.adb without warnings"
a2xi -no-aspect-warnings unknown.adb -run
echo "Exit status $?"
