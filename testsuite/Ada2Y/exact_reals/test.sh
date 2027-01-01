#  Static real expressions are evaluated exactly (RM 4.9 (33))
for unit in exact user_operators wrong; do
  echo "*** $unit"
  a2xi $unit.adb -all-errors -run
  echo "Exit status $?"
done
