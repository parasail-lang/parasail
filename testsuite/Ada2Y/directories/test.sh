#  Correct program: directories.  It produces the same output with GNAT,
#  except that GNAT 16 omits the dot in "a/b/c.d".
a2xi files_and_names.adb -run
echo "Exit status $?"
ls tmp_files 2>/dev/null
