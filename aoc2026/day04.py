# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

import sys


def resolve_instruction(l: str, ops: list[str]) -> str | None:
    instr = ""

    for i, ic in enumerate(ops):
        available_colors = {ic} | {l[j] for j in range(i, len(l), len(ops))}
        available_colors -= {"?"}

        if len(available_colors) >= 2:
            return None

        instr += next(iter(available_colors or "r"))

    return instr


def calc_instructions(barcode: str) -> str | None:
    for i in range(len(barcode)):
        if instr := resolve_instruction(barcode, list(barcode[: i + 1])):
            return "".join(instr)

    return None


def main():
    lines = sys.stdin.read().strip().splitlines()

    print(sum((len(calc_instructions(l)) for l in lines)))
    print(len(calc_instructions("".join(lines))))


if __name__ == "__main__":
    main()
