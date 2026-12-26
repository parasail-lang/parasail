RUN="a2xi ../aaa.a2i"

#  Statements, records, access types and private types, in strict Ada
for unit in gotos variants private_discriminants derived_variants constraints_by_new subprogram_values allocators default_values hidden_operations extensions class_results class_operations controlled_arrays tags operators generic_operators; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
done
