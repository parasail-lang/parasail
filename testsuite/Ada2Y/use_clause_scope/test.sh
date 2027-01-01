#  The scope of use clauses, RM 8.4
for unit in scopes chains generics generic_names formal_names subunits clause_errors name_errors; do
  echo "*** $unit.adb"
  a2xi -all-errors $unit.adb -run
done
