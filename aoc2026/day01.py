# /// script
# requires-python = ">=3.14"
# dependencies = []
# ///

import heapq
import sys

from collections import Counter
from math import prod

nums = [int(l) for l in sys.stdin.read().strip().splitlines()]

counts = Counter(nums)

print(prod((n for n, _ in counts.most_common(3))))
print(prod((n for n, _ in counts.most_common()[-3:])))
