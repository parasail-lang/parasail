#  Objects whose bounds and discriminants can change (AI22-0148-3); see
#  design/rm_3_3_unconstrained_objects_plan.md.  GNAT does not know them.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi -ai-status AI22-0148-3=arg -allow-status arg $unit -run
  echo "Exit status $?"
done
