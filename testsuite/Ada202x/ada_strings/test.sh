RUN="a2xi ../aaa.a2i -I ../../ACATS/support"

#  Ada.Strings and its children, in strict Ada
for unit in fixed_strings unbounded_strings bounded_strings; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
done
