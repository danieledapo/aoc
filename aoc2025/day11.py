# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

from functools import cache
from pathlib import Path

Devices = dict[str, list[str]]


def parse(lines: str) -> Devices:
    res = {}

    for l in lines.splitlines():
        inp, outs = l.split(": ")
        res[inp] = outs.split()

    return res


def main() -> None:
    dev = parse(get_input())

    @cache
    def all_paths(src: str, out: str) -> int:
        if src == out:
            return 1

        return sum(all_paths(c, out) for c in dev.get(src, []))

    print(all_paths("you", "out"))

    print(
        all_paths("svr", "dac") * all_paths("dac", "fft") * all_paths("fft", "out")
        + all_paths("svr", "fft") * all_paths("fft", "dac") * all_paths("dac", "out")
    )


def get_input() -> str:
    here = Path(__file__)
    inp = here.stem + ".txt"
    return open(here.parent / "input" / inp).read().strip()


if __name__ == "__main__":
    main()
