#  The attribute Nonblocking (RM 9.5), which GNAT 16 does not have.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
