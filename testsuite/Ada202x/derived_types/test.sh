RUN="a2xi ../aaa.a2i -I ../../ACATS/support"

#  Operations inherited by untagged derived types, in strict Ada
for unit in local_types library_types; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
done
