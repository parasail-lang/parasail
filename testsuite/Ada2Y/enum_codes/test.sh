#  Enum_Rep and Enum_Val (RM 13.4).  The output is the same with GNAT.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
