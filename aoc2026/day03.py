# /// script
# requires-python = ">=3.14"
# dependencies = []
# ///

import sys


forest = []
trees = []

for row, l in enumerate(sys.stdin.read().strip().splitlines()):
    forest.append(l)
    trees.extend((row, col) for col, t in enumerate(l) if t == "#")


p1 = 0
p2 = 0

for i, (r, c) in enumerate(trees):
    for rr, cc in trees[i + 1 :]:
        dr = rr - r
        dc = cc - c

        if rr + dc >= len(forest) or c - dr < 0:
            continue

        bl = (r + dc, c - dr)
        br = (rr + dc, cc - dr)

        # avoid duplicates
        if (r, c) > bl:
            continue

        if all(forest[y][x] == "#" for y, x in (br, bl)):
            if dr == 0:
                p1 += 1
            p2 += 1

print(p1)
print(p2)
