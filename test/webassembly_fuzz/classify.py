#!/usr/bin/env python3
"""classify.py DIFFS: splits the cases of show.py into wasm == js and wasm
unlike both."""
import re, sys, collections
t = open(sys.argv[1]).read()
cases = re.split(r"^== ", t, flags=re.M)[1:]
val = lambda c, i: c.split("\n")[i][7:]
same_js = [c for c in cases if val(c, 2) == val(c, 3)]
other = [c for c in cases if val(c, 2) != val(c, 3)]
print(len(cases), "wasm==js:", len(same_js), "wasm unlike both:", len(other))
for name, group in (("unlike both", other), ("==js", same_js)):
    fn = collections.Counter()
    for c in group:
        for f in set(re.findall(r"string\.(\w+)|bit_array\.(\w+)", c)):
            fn["".join(f)] += 1
    print(name, fn.most_common(25))
open(sys.argv[1] + ".other", "w").write("".join("== " + c for c in sorted(other, key=len)))
