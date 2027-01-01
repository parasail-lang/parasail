#  Renaming of slices of variables and of named numbers (RM 8.5.1).  The
#  program prints the same with GNAT.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
