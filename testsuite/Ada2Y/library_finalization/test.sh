#  Correct programs: finalization at normal exits and at the end of the
#  program.  They produce the same output with GNAT, except for the message about
#  the exceptions that end "main" and "in_elaboration".
for unit in at_end constrained exits in_elaboration local_collections main use_arrays; do
  echo "*** $unit"
  a2xi $unit.adb -run
  echo "Exit status $?"
done
