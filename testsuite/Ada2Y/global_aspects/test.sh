#  Correct programs with Global aspects (Ada 2022, 6.1.2), and other things that
#  they use: access-to-subprogram values, 'Old, and constants from variables.
export LC_ALL=C   # for the order of the files
for unit in bank use_kinds call_through constants old_values library_use; do
  echo "*** $unit"
  a2xi $unit.adb -run
  echo "Exit status $?"
done
