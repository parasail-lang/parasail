#! /bin/tcsh

# compile Ada files; call with "-h" for help
#
# The compiler proper is written in ParaSail (lib/compiler.ps? etc.).  It is
# run by the Ada interpreter, or it is itself compiled into
# bin/a2x_compiler.exe (see -b2).  It writes an LLVM file <file>.ll for each
# source file <file>.  See design/ada_compiler_plan.md.

set dir_called_from = "$cwd"
set bin_dir = "$0:h"
cd "$bin_dir"
set bin_dir = "$cwd"
cd "$dir_called_from"

set root = "$bin_dir:h"
if ("$root:t" == "install") then
   set root = "$root:h"
endif

set version_string = "Ada LLVM-Based Compiler version 3.0"
set lib = "$root/lib"
set rts = "$lib/ada_rts"
set interpreter = "$root/build/bin/ada202x_main"
set native = "$root/bin/a2x_compiler.exe"

if ("$#argv" == 0) then
   set exit_stat = 0
   goto print_help
endif

# a ':' following a letter means that letter takes an argument
set argv = `getopt "o:O:cm:gikb:lvwdhtxspaAun:I:r:q:" $*`
if ("$status" != 0) then
   set exit_stat = 2
   goto print_help
endif

# default values
set exe = ""
set flags = ()           # flags for the compiler
set front_flags = (-fold-case -compiling)   # flags for the front end
set optim = 0
set link = 1
set checks = 1
set assertions = ignore
set use_interpreter = 0
set keep = 0
set bootstrap = 0
set chatty = 0
set main_name = ""
set do_time = ""
set parcalls = ""

while ("$1" != "--")
   switch ("$1")
      case "-o":
         set exe = "$2"
         shift
         breaksw
      case "-O":
         set optim = "$2"
         set flags = ($flags "-O$2")
         shift
         breaksw
      case "-c":
         set link = 0
         breaksw
      case "-m":
         set main_name = "$2"
         shift
         breaksw
      case "-I":
         set front_flags = ($front_flags -I "$2")
         shift
         breaksw
      case "-r":
         set front_flags = ($front_flags -require-status "$2")
         shift
         breaksw
      case "-q":
         set front_flags = ($front_flags -allow-status "$2")
         shift
         breaksw
      case "-g":
         set flags = ($flags "-g")
         breaksw
      case "-i":
         set use_interpreter = 1
         breaksw
      case "-k":
         set keep = 1
         breaksw
      case "-n":
         switch ("$2")
           case "0":
             set flags = ($flags "--inline=0")
             breaksw
           case "1":
             set flags = ($flags "--inline=20")
             breaksw
           case "2":
             set flags = ($flags "--inline=30")
             breaksw
           default:
             echo "inlining flag -n$2 not recognized"
             set exit_stat = 2
             goto print_help
         endsw
         shift
         breaksw
      case "-b":
         set bootstrap = "$2"
         shift
         breaksw
      case "-a":
         set checks = 1
         breaksw
      case "-A":
         set assertions = check
         breaksw
      case "-u":
         set checks = 0
         breaksw
      case "-l":
         set flags = ($flags "--forward")
         breaksw
      case "-x":
         set parcalls = "off"
         breaksw
      case "-p":
         set parcalls = "on"
         breaksw
      case "-w":
         set front_flags = ($front_flags -listing on)
         breaksw
      case "-s":
         set flags = ($flags "--stack")
         breaksw
      case "-t":
         set do_time = "time"
         breaksw
      case "-v":
         echo "$version_string"
         set chatty = 1
         set flags = ($flags "--verbose")
         breaksw
      case "-d":
         echo "$version_string"
         set chatty = 1
         set flags = ($flags "--debug")
         breaksw
      case "-h":
         set exit_stat = 0
         goto print_help
   endsw
   shift
end
shift # ignore the -- that separates arguments and files

#  With -On, the compiler suppresses checks unless told otherwise.  That is
#  not proper for Ada, where the failure of a check raises an exception.
if ($checks == 1) set flags = ($flags "--checks")

#  ELF, unlike the format of macOS, needs "comdat" sections for objects of which
#  the linker should keep only one
if (`uname` != "Darwin") set flags = ($flags "--comdat")

#  Many Linux compilers link position-independent executables by default, but
#  llc makes position-dependent code there unless told otherwise
set llc = (llc -relocation-model=pic)

if (! -x "$native") then
   set use_interpreter = 1
endif

#  Automatic parallelization of calls makes most programs, the compiler
#  included, slower, so it is used only if requested.
if ("$parcalls" == "") set parcalls = "off"
set front_flags = ($front_flags -parcalls $parcalls -assertions $assertions)

# what to load to run the compiler
set compiler_srcs = ($lib/reflection.psi $lib/reflection.psl \
  $lib/llvm_printer.psi $lib/llvm_printer.psl $lib/psvm_debugging.psl \
  $lib/type_desc_llvm_utils.psi $lib/type_desc_llvm_utils.psl \
  $lib/compiler.psi $lib/compiler.psl)

if ("$use_interpreter" == 1) then
   set compile = ("$interpreter" $front_flags $lib/aaa.a2i \
     -lang parasail $lib/aaa.psi $compiler_srcs $lib/debugger_console.psl \
     -lang ada202x -I "$rts")
   set command = "Compile"
else
   #  One server thread, since more of them make the compiler slower:
   #  they spend their time waiting for locks of the run-time.
   set compile = ("$native" -servers 1 $front_flags $lib/aaa.a2i \
     -lang parasail $lib/aaa.psi $lib/compiled_main.psl \
     -lang ada202x -I "$rts")
   set command = "Compiled_Main"
endif

# optimized programs use an optimized run-time
set debug = "on"
if ("$optim" != "0") set debug = "off"

# scratch files
set tmp = "/tmp/a2xc.$$"
onintr clean_up
set exit_stat = 0
mkdir -p "$tmp"

if ("$bootstrap" != 0) goto do_bootstrap

# separate the object files from the source files
set srcs = ()
set objs = ()
set last_body = ""
foreach i ($*)
   if ("$i:e" == "o") then
      if ("$i" !~ /*) set i = "$dir_called_from/$i"
      set objs = ($objs "$i")
   else if ("$i" =~ -*) then
      echo "switch not understood: $i"
      set exit_stat = 2
      goto print_help
   else if (! -e "$i") then
      echo "File not found: $i"
      set exit_stat = 2
      goto clean_up
   else
      set srcs = ($srcs "$i")
      if ("$i:e" == "adb") set last_body = "$i"
   endif
end

if ($#srcs > 0) then
   if ("$main_name" != "") then
      set flags = ($flags "--main=$main_name")
   else if ("$last_body" != "" && $link == 1) then
      #  The main procedure is in the last body named
      set flags = ($flags "--main-file=$last_body")
   endif
   if ($link == 1) then
      #  Compile the other units of the program as well, but not the library
      set flags = ($flags "--closure=$tmp/closure" "--exclude=$lib/")
   endif
   if ($chatty == 1) echo $compile $srcs -command $command $flags $srcs
   $do_time $compile $srcs -command $command $flags $srcs < /dev/null >& "$tmp/log"
   set exit_stat = $status
   grep -v '^Parsing \|^Starting up\|Installing Debugging Console\|^ *$' "$tmp/log"
   if ($exit_stat != 0) goto clean_up

   if (-e "$tmp/closure") set srcs = ($srcs `cat "$tmp/closure"`)
endif

foreach i ($srcs)
   if (! -e "$i.ll") then
      echo "$i was not compiled"
      set exit_stat = 1
      goto clean_up
   endif
   if ($chatty == 1) echo $llc -O=$optim -filetype=obj "$i.ll" -o "$i.o"
   $llc -O=$optim -filetype=obj "$i.ll" -o "$i.o"
   set exit_stat = $status
   if ($exit_stat != 0) goto clean_up
   if ($keep == 0) rm -f "$i.ll"
   if ("$i" =~ /*) then
      set objs = ($objs "$i.o")
   else
      set objs = ($objs "$dir_called_from/$i.o")
   endif
end

if ($link == 1 && $#objs > 0) then
   if ("$exe" == "") then
      set exe = "a2x.exe"
      if ("$last_body" != "") set exe = "$last_body:t:r.exe"
   endif
   if ("$exe" !~ /*) set exe = "$dir_called_from/$exe"

   foreach i ($lib/aaa.psi.o $lib/aaa.a2i.o $lib/ada_rts.o)
      if (! -e "$i") then
         echo "$i is missing; first compile the library with $bin_dir/a2xc.csh -b1"
         set exit_stat = 1
         goto clean_up
      endif
   end
   set objs = ($objs $lib/ada_rts.o $lib/aaa.a2i.o $lib/aaa.psi.o)
   cd "$root"
   #  Links share an object directory, so do one at a time
   set lock = ()
   mkdir -p build/slow_obj
   if (-x /usr/bin/lockf) then
      set lock = (/usr/bin/lockf -k build/slow_obj/link.lock)
   else if (-x /usr/bin/flock) then
      set lock = (/usr/bin/flock build/slow_obj/link.lock)
   endif
   if ($chatty == 1) then
      $lock make --no-print-directory compiled_a2x_main DEBUG=$debug OBJS="$objs" A2X_EXE="$exe"
      set exit_stat = $status
   else
      $lock make --silent --no-print-directory compiled_a2x_main DEBUG=$debug OBJS="$objs" A2X_EXE="$exe" SILENT=1 >& "$tmp/link"
      set exit_stat = $status
      grep -v "failed command was\|^make: \|^collect2" "$tmp/link"
   endif
   if ($exit_stat != 0) set exit_stat = 1
endif

clean_up:
rm -rf "/tmp/a2xc.$$"
exit $exit_stat

do_bootstrap:
#  1: compile the library; 2: compile the compiler; 3: both
@ do_library = $bootstrap % 2
@ do_compiler = $bootstrap / 2

if ($do_library == 1) then
   #  The standard libraries of the two languages
   echo "Compiling $lib/aaa.a2i and $lib/aaa.psi"
   set libs = ($lib/aaa.a2i $lib/aaa.psi)
   echo "exec $compile -command $command $flags "'"$1" < /dev/null > part.$$.log 2>&1' > $tmp/one
   (echo "$libs[1]"; echo "$libs[2]") | (cd $tmp; xargs -P 2 -n 1 sh $tmp/one)
   set exit_stat = $status
   if ($exit_stat != 0) then
      grep -h -i "error" $tmp/part.*.log
      goto clean_up
   endif
   foreach i ($libs)
      $llc -O=$optim -filetype=obj "$i.ll" -o "$i.o"
      set exit_stat = $status
      if ($exit_stat != 0) goto clean_up
   end

   #  The Ada library.  Load all of it, and then compile a few files at a time.
   echo "Compiling $rts"
   set all = "$tmp/all_units.adb"
   ls $rts | sed -n -e 's/\.ads$//p' | tr '-' '.' | sed -e 's/.*/with &;/' > $all
   echo "procedure All_Units is begin null; end All_Units;" >> $all
   echo "cd $tmp" > $tmp/part
   echo "exec $compile $all -command $command $flags "'"$@" < /dev/null > part.$$.log 2>&1' >> $tmp/part
   ls $rts/*.ad[sb] > $tmp/files
   xargs -P 4 -n 12 sh $tmp/part < $tmp/files
   set exit_stat = $status
   if ($exit_stat != 0) then
      grep -h -i "error" $tmp/part.*.log
      goto clean_up
   endif
   sed -e 's/$/.ll/' $tmp/files | xargs -P 4 -n 1 $llc -O=$optim -filetype=obj
   set exit_stat = $status
   if ($exit_stat != 0) goto clean_up
   #  Make one object file, so that all of it will be linked in
   sed -e 's/$/.o/' $tmp/files | xargs ld -r -o $lib/ada_rts.o
   set exit_stat = $status
   if ($exit_stat != 0) goto clean_up
   sed -e 's/$/.o/' $tmp/files | xargs rm -f
   if ($keep == 0) sed -e 's/$/.ll/' $tmp/files | xargs rm -f
endif

if ($do_compiler == 1) then
   echo "Compiling the compiler"
   set to_compile = ($compiler_srcs $lib/compiler_main.psl)
   if ($checks == 1 && "$optim" != "0") then
      set flags = ($flags:gs/--checks//)    # the compiler is not in Ada
   endif
   if ("$use_interpreter" == 0) then
      set compile = ("$native" -servers 1 $front_flags $lib/aaa.a2i \
        -lang parasail $lib/aaa.psi $compiler_srcs $lib/compiled_main.psl)
   endif
   $do_time $compile -lang parasail $lib/compiler_main.psl -command $command $flags $to_compile < /dev/null
   set exit_stat = $status
   if ($exit_stat != 0) goto clean_up
   set objs = ()
   foreach i ($to_compile)
      $llc -O=$optim -filetype=obj "$i.ll" -o "$i.o"
      set exit_stat = $status
      if ($exit_stat != 0) goto clean_up
      set objs = ($objs "$i.o")
   end
   cd "$root"
   make --silent --no-print-directory compiled_a2x_main_with_interp DEBUG=off OBJS="$objs $lib/aaa.a2i.o $lib/aaa.psi.o" A2X_EXE="$native" SILENT=1
   set exit_stat = $status
endif
goto clean_up

print_help:
echo "$version_string"
echo "Usage: a2xc.csh [flags] file.adb ..."
echo "Compile and link the program whose main procedure is in the last .adb file"
echo "named.  The other units it needs are found as by the interpreter, and"
echo "compiled as well.  Valid flags are"
echo "  -o <file_name> Set executable output file name (default <main>.exe)"
echo "  -m <name>      Set the name of the main procedure"
echo "  -c             Compile only the files named, do not link"
echo "  -I <dir>       Search this directory for other units"
echo "  -r <level>     Require at least this status of an Ada Issue whose feature is"
echo "                 used: proto, arg, ada2y or ada22 (default proto)."
echo "  -q <level>     No warnings for features with at least this status."
echo "  -On            Optimization level, where n is in 0 .. 3."
echo "  -a             Include run-time checks even when optimizing (the default)."
echo "  -A             Check assertions (Assert, Pre, Post, predicates, invariants),"
echo "                 unless a pragma Assertion_Policy says otherwise.  Without"
echo "                 this flag they are ignored, except in the library."
echo "  -u             Unchecked: with -O1 or more, leave out run-time checks."
echo "  -n0            Turn off implicit inlining."
echo "  -n1            Turn on implicit inlining of small routines."
echo "  -n2            Turn on implicit inlining of larger routines."
echo "  -g             Generate source-level debug information."
echo "  -i             Use the interpreter to execute the compiler,"
echo "                 even if bin/a2x_compiler.exe exists."
echo "  -k             Keep the LLVM files (.ll)"
echo "  -b1            Compile the library.  This is needed once, before linking"
echo "  -b2            Compile the compiler into bin/a2x_compiler.exe"
echo "  -b3            Both"
echo "  -l             Linear: do not compile files in parallel."
echo "  -x             eXplicit parallelism only: do not add implicit parallelism."
echo "  -p             Parallelize automatically certain out-of-line calls."
echo "  -s             Use the stack for large local objects."
echo "  -t             Time: Display the execution time for the compiler."
echo "  -v             Print version and other verbose output."
echo "  -d             Print very verbose (debug) output."
echo "  -w             Write the virtual machine instructions to <file>.lst."
echo "  -h             Print this help message"
exit $exit_stat
