#  Correct programs: tampering with containers (RM A.18.2 .. A.18.10).  See
#  design/rm_a_18_2_tampering_and_iterators_plan.md for differences from GNAT.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
