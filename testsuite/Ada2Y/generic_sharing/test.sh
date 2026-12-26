#  Instances that can share the body of a generic unit.  The output is the same
#  whether they do or not, and the same as with GNAT.
for unit in use_library_instances local_instances nested_generics \
    use_clause_on_body; do
  for rule in none library all; do
    echo "*** $unit, -share $rule"
    a2xi -share $rule $unit.adb -run
    echo "Exit status $?"
  done
done
echo "*** What is shared"
a2xi -share report use_library_instances.adb -run | grep Shared
echo "*** Bad rule"
a2xi -share some use_library_instances.adb -run
echo "Exit status $?"
