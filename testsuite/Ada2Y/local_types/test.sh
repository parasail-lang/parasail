#  Correct programs: types declared in subprograms.  Their operations use the
#  frame of the subprogram.  They produce the same output with GNAT.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
