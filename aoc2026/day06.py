# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

import sys
from collections import deque
from itertools import pairwise
from typing import Callable

Wires = dict[int, set[int]]
DMap = dict[int, int]
Pos = tuple[int, int]
XForm = Callable[[Pos], Pos]


def parse(inp: str) -> Wires:
    res = {}
    for l in inp.splitlines():
        src, dsts = l.split("-")
        src = int(src)
        dsts = [int(n) for n in dsts.split(",")]

        for d in dsts:
            res.setdefault(src, set()).add(d)
            res.setdefault(d, set()).add(src)

    return res


def calc_dist_map(wires: Wires, start: int) -> DMap:
    res = {}
    q = deque([(start, 0)])
    while q:
        w, d = q.popleft()
        if w in res:
            continue
        res[w] = d
        for cw in wires[w]:
            q.append((cw, d + 1))

    return res


def get_center_wire(
    corners: list[int], dmap_tl: DMap, dmap_tr: DMap, dmap_bl: DMap
) -> int:
    grid_size = int(len(dmap_tl) ** 0.5)

    centers = None
    for m in (dmap_tl, dmap_tr, dmap_bl):
        ccs = {w for w, d in m.items() if d == grid_size - 1 and w not in corners}
        if centers is None:
            centers = ccs
        else:
            centers &= ccs

    [center] = centers
    return center


def calc_coordinates(wires: Wires, dmap_tl: DMap, dmap_tr: DMap) -> dict[int, Pos]:
    grid_size = int(len(wires) ** 0.5)

    coords = {}
    for w in wires.keys():
        d0 = dmap_tl[w]
        d1 = dmap_tr[w]

        row = ((d0 + d1) - grid_size - 1) // 2 + 1
        col = d0 - row

        coords[w] = (row, col)
    return coords


def find_rototranslation(
    coords: dict[int, Pos], points: dict[int, Pos]
) -> XForm | None:
    xforms: list[XForm] = [
        lambda p: (p[0], p[1]),
        lambda p: (-p[0], p[1]),
        lambda p: (p[0], -p[1]),
        lambda p: (-p[0], -p[1]),
        lambda p: (p[1], p[0]),
        lambda p: (-p[1], p[0]),
        lambda p: (p[1], -p[0]),
        lambda p: (-p[1], -p[0]),
    ]

    offset_to = lambda a, b: ((b[0] - a[0]), (b[1] - a[1]))

    for xform in xforms:
        ok = all(
            offset_to(xform(coords[wa]), xform(coords[wb])) == offset_to(pa, pb)
            for (wa, pa), (wb, pb) in pairwise(points.items())
        )
        if not ok:
            continue

        return xform

    return None


def solve(
    input: str, p2_target: int, p2_mapping: dict[int, tuple[int, int]]
) -> tuple[int, Pos]:
    wires = parse(input)
    grid_size = int(len(wires) ** 0.5)

    corners = [d for d, conns in wires.items() if len(conns) == 2]
    assert len(corners) == 4

    map_c0 = calc_dist_map(wires, corners[0])
    adj_corners = [c for c in corners if map_c0[c] == grid_size - 1]
    map_c1 = calc_dist_map(wires, adj_corners[0])
    map_c2 = calc_dist_map(wires, adj_corners[1])

    p1 = get_center_wire(corners, map_c0, map_c1, map_c2)

    coords = calc_coordinates(wires, map_c0, map_c1)
    xform = find_rototranslation(coords, p2_mapping)
    assert xform is not None

    w, p = next(iter(p2_mapping.items()))
    dr = p[0] - xform(coords[w])[0]
    dc = p[1] - xform(coords[w])[1]

    tp = coords[p2_target]
    p2 = (xform(tp)[0] + dr, xform(tp)[1] + dc)

    return (p1, p2)


def main() -> None:
    print(
        *solve(sys.stdin.read().strip(), 2026, {1: (47, 30), 2: (29, 59), 3: (56, 35)})
    )


if __name__ == "__main__":
    main()
