# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

from pathlib import Path
from typing import Iterator


def parse(inp: str) -> list[list[str]]:
    return [list(l) for l in inp.splitlines()]


def reachable_rolls(grid: list[list[str]]) -> Iterator[tuple[int, int]]:
    for row, l in enumerate(grid):
        for col, c in enumerate(l):
            if c != "@":
                continue

            neighbors = [
                grid[r][c]
                for r in (row - 1, row, row + 1)
                for c in (col - 1, col, col + 1)
                if (r, c) != (row, col)
                and 0 <= r < len(grid)
                and 0 <= c < len(l)
                and grid[r][c] == "@"
            ]

            if len(neighbors) < 4:
                yield row, col


def main() -> None:
    grid = parse(get_input())

    print(len(list(reachable_rolls(grid))))

    p2 = 0
    while rolls := list(reachable_rolls(grid)):
        p2 += len(rolls)
        for r, c in rolls:
            grid[r][c] = "."

    print(p2)


def get_input() -> str:
    here = Path(__file__)
    inp = here.stem + ".txt"
    return open(here.parent / "input" / inp).read().strip()


if __name__ == "__main__":
    main()
