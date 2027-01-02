RUN="a2xi ../aaa.a2i"

#  Illegal programs in strict Ada.  Each error must be on a line marked ERROR.
#  Unconstrained objects without an initial value (AI22-0148-3) count as errors.
for unit in syntax_rules literals membership missing_unit; do
  echo "*** $unit"
  $RUN -require-status ada2y $unit.adb -run
  echo "Exit status $?"
  grep -n "ERROR$" $unit.adb | cut -d: -f1 | tr '\n' ' '
  echo
done
