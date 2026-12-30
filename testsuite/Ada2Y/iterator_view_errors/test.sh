#  Errors in the aspect Iterator_View (RM 5.5.1), and in uses of the packages
#  Stable of the containers (RM A.18.2 .. A.18.10)
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
