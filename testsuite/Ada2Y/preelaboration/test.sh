#  Preelaborated and pure units, and the attribute
#  Preelaborable_Initialization (RM 10.2.1)
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
