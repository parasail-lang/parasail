#  Correct programs: the children of Ada.Calendar, in different time zones.
#  They produce the same output with GNAT.
export LC_ALL=C   # for the order of the files
for zone in UTC America/New_York; do
  export TZ=$zone
  for unit in *.adb; do
    echo "*** $unit $zone"
    a2xi $unit -run
    echo "Exit status $?"
  done
done
