# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///


import sys
from dataclasses import dataclass
from typing import Iterator, Literal


@dataclass
class Instruction:
    ty: Literal["add", "sub"]
    n: int
    pred: tuple[Literal["<", ">"], int] | None

    @staticmethod
    def parse(l: str) -> Instruction:
        _, _, *toks = l.split()
        if toks[0] == "acc":
            ty = "add"
            n = int(toks[2])
        else:
            ty = "sub"
            n = int(toks[0])

        pred = None
        if len(toks) > 3:
            check, cn = toks[5], int(toks[6])
            assert check == "<" or check == ">"
            pred = check, cn

        return Instruction(ty, n, pred)

    def run(self, acc: int) -> int:
        if self.pred:
            check, n = self.pred
            if (check == "<" and acc >= n) or (check == ">" and acc <= n):
                return acc

        if self.ty == "add":
            acc += self.n
        else:
            acc = self.n - acc

        return acc

    def ranges(self, s: int, e: int) -> Iterator[tuple[int, int]]:
        def _invert(s: int, e: int) -> tuple[int, int]:
            if self.ty == "add":
                return s - self.n, e - self.n
            return self.n - e, self.n - s

        if not self.pred:
            yield _invert(s, e)
            return

        check, n = self.pred
        inv_s, inv_e = _invert(s, e)

        if check == "<":
            hi_true = min(inv_e, n - 1)
            if inv_s <= hi_true:
                yield inv_s, hi_true

            lo_false = max(s, n)
            if lo_false <= e:
                yield lo_false, e
        else:
            lo_true = max(inv_s, n + 1)
            if lo_true <= inv_e:
                yield lo_true, inv_e

            hi_false = min(e, n)
            if s <= hi_false:
                yield s, hi_false


def part1(instructions: list[Instruction]) -> int:
    acc = 2026
    for i in instructions:
        acc = i.run(acc)
    return acc


def part2(instructions: list[Instruction]) -> int:
    ranges = [(2026, 2026)]

    for i in instructions[::-1]:
        new_ranges = [r for s, e in ranges for r in i.ranges(s, e)]
        new_ranges.sort()

        ranges = []
        for r in new_ranges:
            if ranges and r[0] <= ranges[-1][1] + 1:
                ranges[-1] = (ranges[-1][0], max(ranges[-1][1], r[1]))
            else:
                ranges.append(r)

    return sum((e - s + 1 for s, e in ranges))


def main() -> None:
    instructions = [Instruction.parse(l) for l in sys.stdin.read().strip().splitlines()]
    print(part1(instructions))
    print(part2(instructions))


if __name__ == "__main__":
    main()
