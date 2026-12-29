# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

from pathlib import Path


def voltage(bank: list[int], batteries: int) -> int:
    v = 0

    for n in range(batteries, 0, -1):
        j = max(range(len(bank) - n + 1), key=lambda k: bank[k])
        v = (v * 10) + bank[j]

        bank = bank[j + 1 :]

    return v


def main() -> None:
    banks = [[int(c) for c in l] for l in get_input().splitlines()]

    p1 = 0
    p2 = 0

    for bank in banks:
        p1 += voltage(bank, 2)
        p2 += voltage(bank, 12)

    print(p1)
    print(p2)


def get_input() -> str:
    here = Path(__file__)
    inp = here.stem + ".txt"
    return open(here.parent / "input" / inp).read().strip()


if __name__ == "__main__":
    main()
