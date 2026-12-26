RUN="a2xi ../aaa.a2i"

#  More units of the run-time library, in strict Ada
for unit in random_numbers lists fixed_strings c_strings; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
done
