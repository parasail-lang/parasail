#  Mistakes in interface types and in types derived from them (RM 3.9.4), and in
#  uses of abstract types (RM 3.9.3), and calls through interfaces that the aspects
#  Nonblocking and Global do not allow (RM 9.5, 6.1.2).
#  Look for a message for each line that has a comment.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
