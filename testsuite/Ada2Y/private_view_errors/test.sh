#  The full declaration of a private type is not visible before its place in the
#  private part (RM 7.3.1).  The lines marked with "Error" in "hidden" and
#  "contract" are illegal; "generics" is correct.
export LC_ALL=C   # for the order of the files
for unit in hidden.ads contract.ads; do
  echo "*** $unit"
  a2xi $unit -all-errors -command none
  echo "Exit status $?"
done
echo "*** generics.adb"
a2xi generics.adb -run
echo "Exit status $?"
