# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

from pathlib import Path
from typing import Iterator


def parse(inp: str) -> Iterator[int]:
    for l in inp.splitlines():
        s = 1 if l[0] == "R" else -1
        yield s * int(l[1:])


def main() -> None:
    c = 50
    p1 = 0
    p2 = 0

    for n in parse(get_input()):
        s = 1 if n > 0 else -1
        for _ in range(abs(n)):
            c = (c + s) % 100
            if c == 0:
                p2 += 1

        if c == 0:
            p1 += 1

    print(p1)
    print(p2)


def get_input() -> str:
    here = Path(__file__)
    inp = here.stem + ".txt"
    return open(here.parent / "input" / inp).read().strip()


if __name__ == "__main__":
    main()
