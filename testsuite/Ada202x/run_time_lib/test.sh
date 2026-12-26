RUN="a2xi ../aaa.a2i -I ../../ACATS/support"

#  The units in lib/ada_rts, and variables that are converted when they are
#  passed as parameters
for unit in numbers file_errors elements elements2 dates occurrences \
  system_etc conversions slices; do
  echo "*** $unit"
  $RUN $unit.adb -run
  echo "Exit status $?"
done

echo "*** A context clause that applies only to a body"
$RUN body_with.ada body_with_main.adb -run
echo "Exit status $?"
