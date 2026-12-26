#  The programs in ada_examples.  They produce the same output with GNAT,
#  except those in ada_examples/errors, which show how errors are reported.
export LC_ALL=C   # for the order of the files
for unit in ../../../ada_examples/*.adb; do
  test -f ${unit%.adb}.ads && continue
  echo "*** $(basename $unit)"
  a2xi $unit -run
  echo "Exit status $?"
done
cp ../../../ada_examples/errors/*.adb .
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
