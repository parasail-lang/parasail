#!/usr/bin/env python3
"""Check that all files have the same descriptor for a type.

The LLVM-generating compiler puts an object for each type descriptor and each
string that a file uses into the LLVM file.  The linker keeps only one of the
objects that have the same name, so they must be the same, byte for byte, in
all files.  The name includes a digest of the contents.  If the digests for one
type differ, the program is still correct, but has several descriptors for it.
That happens for ParaSail programs, since the library is compiled as a part of
the Ada library, but should not happen in Ada.
See design/type_descriptor_sharing_plan.md.

usage: descriptors.py [file.ll ...]

With no arguments, compile some programs one by one, and compare the results.
To compare the files of the library as well:

    bin/a2xc.csh -k -O2 -b3
    python3 testsuite/Ada2Y/descriptors.py lib/*.ll lib/ada_rts/*.ll
"""
import collections
import concurrent.futures
import os
import re
import shutil
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
PROGRAMS = ["ada_examples/word_count.adb", "ada_examples/parallel_qsort.adb",
            "ada_examples/tree_sort.adb", "ada_examples/map_reduce.adb"]
# The definition of an object ends with the bytes of the stream
OBJECT = re.compile(
    r'^(@"[^"\n]*\$Desc\.\w+"|@"\$str\.\w+") = .*?(?:global|constant) (.*?\])\}(?:, comdat)?$',
    re.M | re.S)


def compile_one(program, directory):
    """Return the LLVM file for a program, compiled in its own directory."""
    where = os.path.join(directory, os.path.basename(program)[:-4])
    os.mkdir(where)
    shutil.copy(os.path.join(ROOT, program), where)
    name = os.path.basename(program)
    subprocess.run([os.path.join(ROOT, "bin", "a2xc.csh"), "-k", "-c",
                    "-I", os.path.dirname(os.path.join(ROOT, program)), name],
                   cwd=where, stdin=subprocess.DEVNULL, check=True,
                   stdout=subprocess.DEVNULL, timeout=120)
    return os.path.join(where, name + ".ll")


def compare(files):
    """Compare the objects in the files; return the number of faults."""
    versions = collections.defaultdict(lambda: collections.defaultdict(list))
    total, once = 0, {}
    for file in files:
        with open(file, errors="replace") as f:
            text = f.read()
        for match in OBJECT.finditer(text):
            name, value = match[1], re.sub(r"\s+", " ", match[2])
            versions[name][value].append(os.path.basename(file))
            size = sum(int(n) for n in re.findall(r"\[(\d+) x i8\]",
                                                  value.split("} {")[0]))
            total += size
            once[name] = size

    faults = 0
    for kind, suffix in (("type descriptors", "$Desc."), ("strings", "$str.")):
        found = {n: v for n, v in versions.items() if suffix in n}
        copies = sum(len(f) for v in found.values() for f in v.values())
        different = [n for n, v in found.items() if len(v) > 1]
        print(f"{kind}: {copies} copies of {len(found)}, "
              f"{len(different)} with different copies")
        for name in different[:10]:
            print("   ", name, *(v[0] for v in versions[name].values()))
        faults += len(different)
        if copies <= len(found) and len(files) > 1:
            print("    no duplicates found: is the test still valid?")
            faults += 1
    digests = collections.defaultdict(set)
    for name in versions:
        if "$Desc." in name:
            digests[name.rpartition(".")[0]].add(name)
    several = [name for name, d in digests.items() if len(d) > 1]
    print(f"types: {len(digests)}, {len(several)} with different descriptors")
    for name in several[:10]:
        print("   ", name)
    faults += len(several)
    print(f"bytes of streams: {total}, or {sum(once.values())} "
          "with one copy of each")
    return faults


def main():
    files = sys.argv[1:]
    with tempfile.TemporaryDirectory() as directory:
        if not files:
            with concurrent.futures.ThreadPoolExecutor(4) as pool:
                files = list(pool.map(lambda p: compile_one(p, directory),
                                      PROGRAMS))
        return 1 if compare(files) else 0


if __name__ == "__main__":
    sys.exit(main())
