#  An exception stops the initialization of an object.  The expected output
#  follows the RM; that of GNAT 15.1 differs.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
