# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

import sys
import itertools

from functools import cache
from typing import Callable


Instruction = Callable[[int], int]


def parse(program: str) -> list[Instruction]:
    rules = []

    for l in program.split():
        if l == "[bksp]":
            rules.append(lambda c: c // 10)
        elif l == "[oct]":
            rules.append(lambda c: int(oct(c)[2:]))
        elif l[1] == "/":
            rhs = int(l[2:-1])
            rules.append(lambda c, rhs=rhs: c // rhs)
        elif l[1] == "*":
            rhs = int(l[2:-1])
            rules.append(lambda c, rhs=rhs: c * rhs)
        elif "->" in l:
            src, dst = l[1:-1].split("->")
            rules.append(lambda c, src=src, dst=dst: int(str(c).replace(src, dst)))
        else:
            rhs = int(l[1:-1])
            rules.append(lambda c, rhs=rhs: c * 10 + rhs)

    return rules


def reacheables(rules: list[Instruction], max_presses: int = 0) -> set[int]:
    @cache
    def _inner(max_presses: int) -> set[int]:
        if max_presses == 0:
            return set()

        digits = _inner(max_presses - 1)
        digits.add(0)

        res = set()
        for d in digits:
            for r in rules:
                n = r(d)
                res.add(n if n <= 9999 else d)

        return res

    return _inner(max_presses)


def main() -> None:
    rules = parse(sys.stdin.read().strip())
    print(sum(reacheables(rules, 3)))

    n = 0
    for i in range(100):
        nn = sum(reacheables(rules, i + 1))
        if n == nn:
            break
        n = nn
    print(n)


if __name__ == "__main__":
    main()
