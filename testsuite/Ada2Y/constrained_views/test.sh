#  Whether a parameter or a designated object is constrained, if its
#  discriminants have defaults: RM 3.3 (23.1 - 23.10), 3.7.2, 4.8 (6), 6.4.1
for unit in called_implicitly.adb designated.adb parameters.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
