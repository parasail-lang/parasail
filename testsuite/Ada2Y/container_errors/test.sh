#  Changes of elements of constant containers and of sets (RM 4.1.6, 5.5.2)
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
