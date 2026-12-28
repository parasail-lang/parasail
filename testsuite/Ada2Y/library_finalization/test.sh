#  Correct programs: finalization at normal exits and at the end of the
#  program.  They produce the same output with GNAT, except for the message about
#  the exception that ends "main".
for unit in at_end exits local_collections main; do
  echo "*** $unit"
  a2xi $unit.adb -run
  echo "Exit status $?"
done
