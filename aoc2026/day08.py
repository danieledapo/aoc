# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

import sys
from dataclasses import dataclass
from math import isqrt


@dataclass
class Spec:
    seed: str
    pwd_start: int
    pwd_length: int


def parse(inp: str) -> Spec:
    for l in inp.splitlines():
        if l.startswith("Seed:"):
            seed = l.removeprefix("Seed: ")
        elif l.startswith("Password start:"):
            start = int(l.removeprefix("Password start: "))
        elif l.startswith("Password length:"):
            length = int(l.removeprefix("Password length: "))

    return Spec(seed, start, length)


def gen_pwd(spec: Spec) -> str:
    start = spec.pwd_start - 1

    def get_letter(i):
        if i < len(spec.seed):
            return spec.seed[i]
        i -= len(spec.seed)
        t = (isqrt(8 * i + 1) - 1) // 2
        return get_letter(t + (t + 1) * (t + 2) // 2 - 1 - i)

    return "".join(get_letter(i) for i in range(start, start + spec.pwd_length))


def main() -> None:
    spec = parse(sys.stdin.read().strip())
    print(gen_pwd(spec))
    print(gen_pwd(Spec(spec.seed, spec.pwd_start + 100000000000000, spec.pwd_length)))


if __name__ == "__main__":
    main()
