# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

from pathlib import Path
from typing import Iterator


def parse(inp: str) -> Iterator[range]:
    for s in inp.split(","):
        a, b = s.split("-")
        yield range(int(a), int(b) + 1)


def is_invalid(s: str, prefix: str) -> bool:
    if not prefix:
        return False

    while s.startswith(prefix):
        s = s[len(prefix) :]

    return not s


def main() -> None:
    p1 = 0
    p2 = 0

    for r in parse(get_input()):
        for n in r:
            s = str(n)
            if len(s) % 2 == 0 and is_invalid(s, s[: len(s) // 2]):
                p1 += n

            if any((is_invalid(s, s[:i]) for i in range(len(s)))):
                p2 += n

    print(p1)
    print(p2)


def get_input() -> str:
    here = Path(__file__)
    inp = here.stem + ".txt"
    return open(here.parent / "input" / inp).read().strip()


if __name__ == "__main__":
    main()
