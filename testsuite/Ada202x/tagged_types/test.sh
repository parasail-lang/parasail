RUN="a2xi ../aaa.a2i -I ../../ACATS/support"

#  Tagged types, class-wide types and interfaces, in strict Ada
for unit in shape_calls class_access view_conversions view_operands \
  interface_calls interface_parents interface_classes class_renaming \
  double_dispatch tagged_equality class_equality abstract_calls \
  child_units; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
done
