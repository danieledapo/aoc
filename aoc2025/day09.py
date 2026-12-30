# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

from bisect import bisect_left
from itertools import combinations
from pathlib import Path
from typing import Iterator

Pos = tuple[int, int]


def parse(inp: str) -> Iterator[Pos]:
    for line in inp.splitlines():
        if line.strip():
            x, y = map(int, line.split(","))
            yield (x, y)


def build_valid_grid(
    red: list[Pos],
) -> tuple[list[int], list[int], list[list[int]]]:
    # Collect x, x+1 and y, y+1 to represent inclusive integer tiles as half-open [start, end) intervals
    xs = sorted({coord for x, _ in red for coord in (x, x + 1)})
    ys = sorted({coord for _, y in red for coord in (y, y + 1)})

    nx = len(xs) - 1
    ny = len(ys) - 1

    v_edges: list[tuple[int, int, int]] = []  # (x, y_min, y_max)
    h_edges: list[tuple[int, int, int]] = []  # (y, x_min, x_max)
    for i in range(len(red)):
        x1, y1 = red[i]
        x2, y2 = red[(i + 1) % len(red)]
        if x1 == x2:
            v_edges.append((x1, min(y1, y2), max(y1, y2)))
        elif y1 == y2:
            h_edges.append((y1, min(x1, x2), max(x1, x2)))

    # Mark each compressed cell as valid if it's on the boundary or inside the polygon
    valid = [[0] * nx for _ in range(ny)]

    # 1. Mark boundary edges (1-tile thick)
    for x, y1, y2 in v_edges:
        ix = bisect_left(xs, x)
        iy1 = bisect_left(ys, y1)
        iy2 = bisect_left(ys, y2 + 1)
        for j in range(iy1, iy2):
            valid[j][ix] = 1

    for y, x1, x2 in h_edges:
        iy = bisect_left(ys, y)
        ix1 = bisect_left(xs, x1)
        ix2 = bisect_left(xs, x2 + 1)
        for i in range(ix1, ix2):
            valid[iy][i] = 1

    # 2. Fill interior using even-odd ray casting along each compressed row
    for j in range(ny):
        ym = ys[j] + 0.5
        # Find all vertical edges strictly spanning ym
        crossings = sorted(x for x, y1, y2 in v_edges if y1 < ym < y2)
        for k in range(0, len(crossings), 2):
            if k + 1 < len(crossings):
                x_start = bisect_left(xs, crossings[k])
                x_end = bisect_left(xs, crossings[k + 1] + 1)
                for i in range(x_start, x_end):
                    valid[j][i] = 1

    # 3. Build weighted 2D prefix sum (storing actual tile area per cell)
    pref = [[0] * (nx + 1) for _ in range(ny + 1)]
    for j in range(ny):
        h = ys[j + 1] - ys[j]
        row_sum = 0
        for i in range(nx):
            if valid[j][i]:
                row_sum += (xs[i + 1] - xs[i]) * h
            pref[j + 1][i + 1] = pref[j][i + 1] + row_sum

    return xs, ys, pref


def main() -> None:
    red = list(parse(get_input()))

    print(
        max(
            (1 + abs(x1 - x0)) * (1 + abs(y1 - y0))
            for (x0, y0), (x1, y1) in combinations(red, 2)
        )
    )

    xs, ys, pref = build_valid_grid(red)

    def rect_valid_area(x0: int, y0: int, x1: int, y1: int) -> int:
        ix0 = bisect_left(xs, min(x0, x1))
        ix1 = bisect_left(xs, max(x0, x1) + 1)
        iy0 = bisect_left(ys, min(y0, y1))
        iy1 = bisect_left(ys, max(y0, y1) + 1)
        return pref[iy1][ix1] - pref[iy0][ix1] - pref[iy1][ix0] + pref[iy0][ix0]

    candidates = sorted(
        (
            ((1 + abs(x1 - x0)) * (1 + abs(y1 - y0)), x0, y0, x1, y1)
            for (x0, y0), (x1, y1) in combinations(red, 2)
        ),
        key=lambda p: p[0],
        reverse=True,
    )

    print(
        next(
            (
                area
                for area, x0, y0, x1, y1 in candidates
                if rect_valid_area(x0, y0, x1, y1) == area
            ),
        )
    )


def get_input() -> str:
    here = Path(__file__)
    inp = here.stem + ".txt"
    return open(here.parent / "input" / inp).read().strip()


if __name__ == "__main__":
    main()
