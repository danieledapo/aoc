# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

import sys

Pos = tuple[int, int]
Circuit = dict[Pos, set[Pos]]

UP = (-1, 0)
DOWN = (1, 0)
LEFT = (0, -1)
RIGHT = (0, 1)

CONNECTIONS_BY_TYPE = {
    "|": {UP, DOWN},
    "-": {LEFT, RIGHT},
    "F": {DOWN, RIGHT},
    "7": {DOWN, LEFT},
    "L": {UP, RIGHT},
    "J": {UP, LEFT},
    ".": {UP, DOWN, LEFT, RIGHT},
    "#": {},
}


def parse(inp: str) -> dict[Pos, set[Pos]]:
    lines = inp.splitlines()

    res = {}
    for row, l in enumerate(lines):
        for col, ch in enumerate(l):
            res[(row, col)] = {
                (row + dr, col + dc)
                for dr, dc in CONNECTIONS_BY_TYPE[ch]
                if 0 <= row + dr < len(lines) and 0 <= col + dc < len(l)
            }
    return res


def solve(circuit: Circuit, p2: bool) -> Circuit:
    prev = None
    while prev != circuit:
        prev = circuit.copy()
        for p in circuit:
            if len(circuit[p]) == 2:
                continue

            # remove connections that are incompatible with neighbors
            new_conns = circuit[p] - {q for q in circuit[p] if p not in circuit[q]}
            if len(new_conns) != len(circuit[p]):
                circuit[p] = new_conns

            # if there are exactly two solved neighbors the current cell
            # must be solved as well
            solved_neighbors = {q for q in circuit[p] if len(circuit[q]) == 2}
            if len(solved_neighbors) == 2 and circuit[p] != solved_neighbors:
                circuit[p] = solved_neighbors

            # for part2 keep, if a neighbor is solved follow its direction
            # until the first unsolved cell. It cannot be a valid neighbor
            # of the current cell because it would form a loop.
            if p2 and len(solved_neighbors) == 1 and len(circuit[p]) > 2:
                q, (b,) = p, solved_neighbors
                while len(circuit[b]) == 2:
                    q, (b,) = b, circuit[b] - {q}

                circuit[p].discard(b)

    return circuit


def calc_score(circuit: Circuit) -> int:
    COST = {"|": 2, "-": 3, "F": 5, "7": 7, "L": 11, "J": 13, ".": 0}

    return sum(
        COST[t] * (1 + row + col * 1000)
        for row, col in circuit
        for t, conns in CONNECTIONS_BY_TYPE.items()
        if conns == {(r - row, c - col) for r, c in circuit[(row, col)]}
    )


def main() -> None:
    circuit = parse(sys.stdin.read().strip())
    print(calc_score(solve(circuit, False)))
    print(calc_score(solve(circuit, True)))


if __name__ == "__main__":
    main()
