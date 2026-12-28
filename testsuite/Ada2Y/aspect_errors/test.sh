#  Aspects of the wrong entity, twice, or without a value (RM 13.1.1)
#  Aspects of the wrong entity, twice, or without a value (RM 13.1.1)
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
