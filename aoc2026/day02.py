# /// script
# requires-python = ">=3.14"
# dependencies = []
# ///

import sys

from collections import Counter
from typing import Iterable


PATTERN = "roygbv"


def calc_total_dist(prog: Iterable[str], pos: int = 0) -> tuple[int, int]:
    total = 0

    for c in prog:
        ix = PATTERN.find(c)
        if ix == pos:
            total += len(PATTERN)
        else:
            total += (ix - pos) % len(PATTERN)

        pos = ix

    return total, pos


prog = sys.stdin.read().strip()
print(calc_total_dist(prog)[0])


counts = Counter(prog)
total = 0
pos = 0

for col in reversed(PATTERN[1:] + PATTERN[0]):
    count = counts.get(col, 0)
    if count == 0:
        continue
    d, pos = calc_total_dist(col, pos)
    total += d + len(PATTERN) * (count - 1)

print(total)
