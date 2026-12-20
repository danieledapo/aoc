# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

import dataclasses
import sys
from collections import deque
from heapq import heappop, heappush
from math import prod

Pos = tuple[int, int]


class Map:
    crystals: set[Pos]
    robots: set[Pos]
    shelters: set[Pos]
    dmap: dict[Pos, int]

    def __init__(self, crystals: set[Pos], robots: set[Pos], shelters: set[Pos]):
        self.crystals = crystals
        self.robots = robots
        self.shelters = shelters

        self.dmap = {}
        for p in self.shelters:
            q = deque([(0, p)])

            while q:
                d, (row, col) = q.popleft()
                if (row, col) in self.crystals:
                    continue

                if d > self.dmap.get((row, col), d):
                    continue

                self.dmap[(row, col)] = d
                for dr, dc in [(0, 1), (0, -1), (1, 0), (-1, 0)]:
                    q.append((d + 1, (row + dr, col + dc)))

    @staticmethod
    def parse(inp: str) -> Map:
        crystals = set()
        robots = set()
        shelters = set()

        for row, l in enumerate(inp.splitlines()):
            for col, c in enumerate(l):
                if c == "@":
                    robots.add((row, col))
                elif c == "#":
                    crystals.add((row, col))
                elif c == "S":
                    shelters.add((row, col))

        return Map(crystals, robots, shelters)

    def fewest_instructions(self, inp: set[Pos]) -> int:
        def score(robots):
            return max((self.dmap[r] for r in robots))

        res = 0

        robots = frozenset(inp)
        stack = [(score(robots), 0, robots)]
        seen = set()
        while stack:
            _, d, robots = heappop(stack)
            if score(robots) == 0:
                res += d
                break

            if robots in seen:
                continue
            seen.add(robots)

            for dr, dc in [(0, 1), (0, -1), (1, 0), (-1, 0)]:
                new_robots = []
                for r, c in robots:
                    pp = r + dr, c + dc
                    new_robots.append(pp if pp not in self.crystals else (r, c))

                rbs = frozenset(new_robots)
                heappush(stack, (d + score(rbs), d + 1, rbs))

        return res


def parse(inp: str) -> list[Map]:
    return [Map.parse(g) for g in inp.split("\n\n")]


def solve(m: Map, p2: bool) -> int:
    if p2:
        return m.fewest_instructions(m.robots)
    else:
        return sum((m.fewest_instructions({r}) for r in m.robots))


def main() -> None:
    maps = parse(sys.stdin.read().strip())
    print(prod((solve(m, p2=False) for m in maps)))
    print(prod((solve(m, p2=True) for m in maps)))


if __name__ == "__main__":
    main()
