#  Elementary in out and out parameters are passed by copy
for unit in main names protected_and_private access_to_subprogram replaced_objects; do
  echo "*** $unit.adb"
  a2xi $unit.adb -run
done
