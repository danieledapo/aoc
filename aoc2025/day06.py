# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

from math import prod
from pathlib import Path


def part1(inp: str) -> int:
    ls = inp.splitlines()
    nums = [[int(n) for n in l.split()] for l in ls[:-1]]
    ops = ls[-1].split()

    p1 = 0
    for c in range(len(nums[0])):
        ns = [nn[c] for nn in nums]
        p1 += sum(ns) if ops[c] == "+" else prod(ns)

    return p1


def part2(inp: str) -> int:
    grid = inp.splitlines()

    nums, ops = grid[:-1], grid[-1]

    p2 = 0
    op = None
    operands = []
    for c in range(len(grid[0])):
        if all((nn[c] == " " for nn in nums)):
            p2 += op(operands) if op else 0
            operands = []
            op = None
            continue

        if c < len(ops) and ops[c] == "+":
            op = sum
        elif c < len(ops) and ops[c] == "*":
            op = prod

        operands.append(int("".join((l[c] for l in nums if l[c] != " "))))

    p2 += op(operands) if op else 0

    return p2


def main() -> None:
    inp = get_input()

    print(part1(inp))
    print(part2(inp))


def get_input() -> str:
    here = Path(__file__)
    inp = here.stem + ".txt"
    return open(here.parent / "input" / inp).read().strip()


if __name__ == "__main__":
    main()
