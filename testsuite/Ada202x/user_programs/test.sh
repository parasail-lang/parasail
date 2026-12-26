RUN="a2xi ../aaa.a2i -I ../../ACATS/support"

#  Typical user programs.  They produce the same output with GNAT.
for unit in words sorting linked_list scopes dispatching own_container \
  numerics mixed; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
done
