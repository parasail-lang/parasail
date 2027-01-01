#!/bin/sh
for f in handled_returns failing_finalize constrained_parts collections; do
   a2xi $f.adb -run </dev/null
done
