RUN="a2xi ../aaa.a2i -I ../../ACATS/support"

#  Generic units, local packages and use clauses, in strict Ada
for unit in packages formals library local_package recursion used; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
done
