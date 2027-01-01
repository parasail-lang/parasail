#  Elementary in out and out parameters are passed by copy
for unit in main names protected_and_private access_to_subprogram replaced_objects function_calls\
  kinds_of_actuals copy_time; do
  echo "*** $unit.adb"
  a2xi $unit.adb -run
done
