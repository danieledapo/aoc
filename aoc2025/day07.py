# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

from collections import defaultdict
from pathlib import Path


def parse(inp: str) -> list[str]:
    return inp.splitlines()


def main() -> None:
    grid = parse(get_input())
    r, c = next(
        (
            (row, col)
            for row, l in enumerate(grid)
            for col, c in enumerate(l)
            if c == "S"
        )
    )

    beams = {c: 1}

    p1 = 0
    while True:
        r += 1
        if r >= len(grid):
            break

        bb = defaultdict(int)
        for c, t in beams.items():
            if grid[r][c] == "^":
                p1 += 1
                bb[c - 1] += t
                bb[c + 1] += t
            else:
                bb[c] += t
        beams = bb

    print(p1)
    print(sum(beams.values()))


def get_input() -> str:
    here = Path(__file__)
    inp = here.stem + ".txt"
    return open(here.parent / "input" / inp).read().strip()


if __name__ == "__main__":
    main()
