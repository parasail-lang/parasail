#  Conditional expressions of a class-wide type (RM 4.5.7).  The output is the same with GNAT.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
