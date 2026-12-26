RUN="a2xi ../aaa.a2i"

#  Tasks, protected objects and subunits, in strict Ada
for unit in servers queues components indexes main_unit; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
done
