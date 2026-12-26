RUN="a2xi ../aaa.a2i"

#  Illegal programs in strict Ada.  Each error must be on a line marked ERROR.
for unit in syntax_rules literals membership missing_unit; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
  grep -n "ERROR$" $unit.adb | cut -d: -f1 | tr '\n' ' '
  echo
done
