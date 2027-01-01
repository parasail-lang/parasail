#  Nonreturning subprograms (RM 6.5.1).  The output of main is the same with GNAT.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
