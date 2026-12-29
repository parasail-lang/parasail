#  Correct programs: renaming, calling and passing predefined and inherited
#  operators of types declared in packages.  They produce the same output
#  with GNAT.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
