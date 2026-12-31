#  Pre and Post of access-to-subprogram types
export LC_ALL=C   # for the order of the files
for unit in derived names profiles use_packages; do
  echo "*** $unit.adb"
  a2xi $unit.adb -run
done
