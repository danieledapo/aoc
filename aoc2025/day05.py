# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

from pathlib import Path


def parse(inp: str) -> tuple[list[range], list[int]]:
    f, i = inp.split("\n\n")

    fresh = [range(*map(int, l.split("-"))) for l in f.splitlines()]
    ingredients = [int(n) for n in i.splitlines()]

    return fresh, ingredients


def compact_ranges(ranges: list[range]) -> list[range]:
    res = []
    for r in sorted(ranges, key=lambda r: r.start):
        if not res or r.start > res[-1].stop:
            res.append(r)
        else:
            res[-1] = range(res[-1].start, max(res[-1].stop, r.stop))

    return res


def main() -> None:
    fresh, ingredients = parse(get_input())
    fresh = compact_ranges(fresh)

    p1 = 0
    for ing in ingredients:
        if any((ing in f for f in fresh)):
            p1 += 1
    print(p1)

    print(sum((r.stop - r.start + 1) for r in fresh))


def get_input() -> str:
    here = Path(__file__)
    inp = here.stem + ".txt"
    return open(here.parent / "input" / inp).read().strip()


if __name__ == "__main__":
    main()
