#  Correct programs: the packages Stable of the containers (RM A.18.2 ..
#  A.18.10) and the aspect Iterator_View (RM 5.5.1, 5.5.2).  GNAT 16.2 has
#  neither.  See design/rm_a_18_stable_containers_plan.md.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
