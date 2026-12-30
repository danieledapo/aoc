# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

from itertools import combinations
from math import hypot, prod
from pathlib import Path

Pos = tuple[int, int, int]


def parse(inp: str) -> list[Pos]:
    res = []
    for l in inp.splitlines():
        x, y, z = map(int, l.split(","))
        res.append((x, y, z))
    return res


def main() -> None:
    junctions = parse(get_input())

    closest = []
    for i, a in enumerate(junctions):
        for b in junctions[i + 1 :]:
            d = hypot(a[0] - b[0], a[1] - b[1], a[2] - b[2])
            closest.append((d, a, b))

    closest.sort()

    circuits = {}
    jun_to_circuit = {}
    for i, (_, ja, jb) in enumerate(closest):
        match (jun_to_circuit.get(ja), jun_to_circuit.get(jb)):
            case (None, None):
                cid = len(jun_to_circuit)
                jun_to_circuit[ja] = jun_to_circuit[jb] = cid
                circuits[cid] = {ja, jb}

            case (cid, None):
                circuits[cid].add(jb)
                jun_to_circuit[jb] = cid

            case (None, cid):
                circuits[cid].add(ja)
                jun_to_circuit[ja] = cid

            case (cida, cidb) if cida != cidb:
                circuits[cida] |= circuits[cidb]
                for jun in circuits[cidb]:
                    jun_to_circuit[jun] = cida
                del circuits[cidb]

                if len(circuits) == 1:
                    print(ja[0] * jb[0])

        if i == 999:
            print(prod(sorted(map(len, circuits.values()), reverse=True)[:3]))


def get_input() -> str:
    here = Path(__file__)
    inp = here.stem + ".txt"
    return open(here.parent / "input" / inp).read().strip()


if __name__ == "__main__":
    main()
