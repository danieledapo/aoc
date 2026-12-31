# /// script
# requires-python = ">=3.15"
# dependencies = [
#     "numpy>=2.6.0",
#     "scipy>=1.18.1",
# ]
# ///

from collections import deque
from dataclasses import dataclass
from pathlib import Path

import numpy as np
from scipy.optimize import Bounds, LinearConstraint, milp


@dataclass
class ManualLine:
    lights: str
    buttons: list[list[int]]
    joltage: list[int]

    @staticmethod
    def parse(l: str) -> ManualLine:
        diagram = ""
        buttons = []
        joltage = []

        for part in l.split():
            c, d = part[0], part[1:-1]

            if c == "[":
                diagram = d
                continue

            nums = [int(n) for n in d.split(",")]
            if c == "(":
                buttons.append(nums)
            elif c == "{":
                joltage = nums

        return ManualLine(diagram, buttons, joltage)


def lights_button_presses(ml: ManualLine) -> int:
    def min_presses(lights: int, buttons: list[int]) -> int:
        dist = {0: 0}
        queue = deque([0])
        while queue:
            state = queue.popleft()
            if state == lights:
                return dist[state]

            for b in buttons:
                nxt = state ^ b
                if nxt not in dist:
                    dist[nxt] = dist[state] + 1
                    queue.append(nxt)

        raise ValueError("no solution")

    lights = sum((1 if c == "#" else 0) << i for i, c in enumerate(ml.lights))
    buttons = [sum(1 << i for i in b) for b in ml.buttons]

    return min_presses(lights, buttons)


def joltage_button_presses(ml: ManualLine):
    A = np.array(
        [[(i in button) for button in ml.buttons] for i in range(len(ml.joltage))]
    )

    result = milp(
        c=np.ones(len(ml.buttons)),            # minimize total presses
        integrality=np.ones(len(ml.buttons)),  # every x[j] is integer
        bounds=Bounds(0, np.inf),              # x[j] >= 0
        constraints=LinearConstraint(A, ml.joltage, ml.joltage),
    )  # fmt: off

    assert result.success, result.message
    return round(result.fun)


def main() -> None:
    lines = [ManualLine.parse(l) for l in get_input().splitlines()]

    print(sum((lights_button_presses(ml) for ml in lines)))
    print(sum((joltage_button_presses(ml) for ml in lines)))


def get_input() -> str:
    here = Path(__file__)
    inp = here.stem + ".txt"
    return open(here.parent / "input" / inp).read().strip()


if __name__ == "__main__":
    main()
