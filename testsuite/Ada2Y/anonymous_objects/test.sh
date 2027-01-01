#  Correct programs: objects without a name, of which only a part is used, are
#  finalized.  They produce the same output with GNAT, except where a comment
#  in the program says so.
for unit in selection scopes conversions memberships ranges \
    class_wide named_iterators aliased_operands aliased_iterators \
    task_results declared_ranges derived_defaults box_components; do
  echo "*** $unit"
  a2xi $unit.adb -run
  echo "Exit status $?"
done
