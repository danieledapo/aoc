# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

from dataclasses import dataclass
from pathlib import Path
from typing import Iterator

RC = tuple[int, int]


@dataclass
class Shape:
    coords: list[RC]

    def max(self) -> RC:
        r = max(r for r, _ in self.coords)
        c = max(c for _, c in self.coords)
        return r, c

    def area(self) -> int:
        return len(self.coords)

    def flip(self) -> Shape:
        return Shape([(r, -c) for r, c in self.coords])

    def rotations(self) -> Iterator[Shape]:
        cur = self.coords[:]
        for _ in range(4):
            yield Shape(cur)
            cur = [(c, -r) for r, c in cur]

    def all_orientations(self) -> Iterator[Shape]:
        yield from self.rotations()
        yield from self.flip().rotations()

    def normalize(self) -> Shape:
        min_r = min(r for r, _ in self.coords)
        min_c = min(c for _, c in self.coords)
        return Shape([(r - min_r, c - min_c) for r, c in self.coords])


@dataclass
class Region:
    width: int
    height: int
    counts: list[int]

    def can_fit(self, shapes: list[list[Shape]]) -> bool:
        available = self.width * self.height
        needed_area = sum(
            self.counts[i] * shapes[i][0].area() for i in range(len(self.counts))
        )
        return needed_area <= available

    def placeability_bitmap(self, s: Shape, tl: RC) -> int:
        r0, c0 = tl

        mask = 0
        for r, c in s.coords:
            mask |= 1 << ((r0 + r) * self.width + (c0 + c))

        return mask

    def nest(self, shapes: list[list[Shape]]):
        if not self.can_fit(shapes):
            return False

        # Build list of pieces to place, sorted by area descending for faster pruning
        pieces = [i for i, count in enumerate(self.counts) for _ in range(count)]
        pieces.sort(key=lambda i: shapes[i][0].area(), reverse=True)

        # Precompute bitmask placements for each shape index in this WxH grid
        placements = {}
        for si, orientations in enumerate(shapes):
            placements[si] = []

            for s in orientations:
                max_r, max_c = s.max()
                placements[si].extend(
                    (
                        self.placeability_bitmap(s, (r0, c0))
                        for r0 in range(self.height - max_r)
                        for c0 in range(self.width - max_c)
                    )
                )

        def backtrack(i: int, board: int, last_mask_idx: int):
            if i == len(pieces):
                return True

            shape_idx = pieces[i]
            masks = placements[shape_idx]

            # Symmetry breaking: if this piece is identical to the previous one,
            # only try placements with an index greater than the previous piece's.
            start = last_mask_idx + 1 if (i > 0 and pieces[i] == pieces[i - 1]) else 0

            for m_idx in range(start, len(masks)):
                m = masks[m_idx]
                if (board & m) == 0 and backtrack(i + 1, board | m, m_idx):
                    return True

            return False

        return backtrack(0, 0, -1)


def parse(inp: str) -> tuple[list[Shape], list[Region]]:
    shapes = []
    regions = []

    for block in inp.split("\n\n"):
        lines = block.splitlines()

        if lines[0][-1] == ":":
            idx = int(lines[0].replace(":", "").strip())
            coords = [
                (row, col)
                for row, l in enumerate(lines[1:])
                for col, c in enumerate(l)
                if c == "#"
            ]

            assert idx == len(shapes)
            shapes.append(Shape(coords))
            continue

        for line in lines:
            size, counts = line.split(": ")
            w, h = map(int, size.split("x"))
            counts = [int(n) for n in counts.split()]
            regions.append(Region(w, h, counts))

    return shapes, regions


def main() -> None:
    shapes, regions = parse(get_input())

    shapes_orientations = [
        [s.normalize() for s in shape.all_orientations()] for shape in shapes
    ]

    print(sum((r.nest(shapes_orientations) for r in regions)))


def get_input() -> str:
    here = Path(__file__)
    inp = here.stem + ".txt"
    return open(here.parent / "input" / inp).read().strip()


if __name__ == "__main__":
    main()
