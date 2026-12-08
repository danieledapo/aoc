# /// script
# requires-python = ">=3.15"
# dependencies = [
#     "z3-solver>=5.5.0.0",
# ]
# ///

import sys

import z3


def zx(name: str):
    return z3.Real(f"{name}.x")


def zy(name: str):
    return z3.Real(f"{name}.y")


def parse(inp: str) -> z3.Solver:
    solver = z3.Solver()

    for l in inp.splitlines():
        parts = l.split()

        name = parts[0]
        if parts[2] == "at":
            x, y = [int(n) for n in parts[3].split(",")]
            solver.add(zx(name) == x, zy(name) == y)
        elif parts[2] == "between":
            a, b = parts[3], parts[5]
            solver.add(zx(name) == (zx(a) + zx(b)) / 2)
            solver.add(zy(name) == (zy(a) + zy(b)) / 2)
        elif parts[2]:
            dx, dy = [int(n) for n in parts[2].split(",")]
            from_ = parts[4]
            solver.add(zx(name) == zx(from_) + dx)
            solver.add(zy(name) == zy(from_) + dy)

    return solver


def main() -> None:
    solver = parse(sys.stdin.read().strip())
    solver.check()
    sol = solver.model()

    print(f"{sol[zx('SHOVEL')]},{sol[zy('SHOVEL')]}")
    print(f"{sol[zx('X')]},{sol[zy('X')]}")


if __name__ == "__main__":
    main()
