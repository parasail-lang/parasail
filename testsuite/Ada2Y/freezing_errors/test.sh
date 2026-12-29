#  Uses of private types and deferred constants before their full declarations
#  (RM 13.14): those in "premature" and "early" are errors, those in "pk" are not.
export LC_ALL=C   # for the order of the files
for unit in premature allowed; do
  echo "*** $unit"
  a2xi $unit.adb -all-errors -run
  echo "Exit status $?"
done
