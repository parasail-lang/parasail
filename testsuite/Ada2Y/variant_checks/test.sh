#  Components of variants (RM 4.1.3 (15)): Constraint_Error is raised if the
#  object does not have the component.  The output is the same as with GNAT.
for unit in kinds.adb uses.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
