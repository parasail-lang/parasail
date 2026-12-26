RUN="a2xi ../aaa.a2i -I ../../ACATS/support"

#  Each check that fails to raise Constraint_Error prints "WRONG"
for unit in scalars arrays aggregates booleans division compatible_bounds; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
done
