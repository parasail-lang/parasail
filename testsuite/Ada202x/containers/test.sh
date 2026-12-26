RUN="a2xi ../aaa.a2i -I ../../ACATS/support"

#  Ada.Containers, in strict Ada
for unit in vectors ordered_maps ordered_sets hashed_containers; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
done
