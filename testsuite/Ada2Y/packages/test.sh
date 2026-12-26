#  Correct programs: packages.  They produce the same output with GNAT.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  test -f ${unit%.adb}.ads && continue
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
