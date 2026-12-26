RUN="a2xi ../aaa.a2i -I ../../ACATS/support"

#  Access values, in strict Ada
for unit in access_params access_lists null_access subprogram_params \
  subprogram_values allocators array_pointers; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
done
