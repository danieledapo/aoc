# /// script
# requires-python = ">=3.15"
# dependencies = []
# ///

from collections import deque
import sys


DIRS = [
    (-1, 0),
    (1, 0),
    (0, -1),
    (0, 1),
]


def parse_room(rows):
    return {
        (x, y): tile
        for y, row in enumerate(rows)
        for x, tile in enumerate(row)
        if tile != "#"
    }


def flatten(room, doors, steps, entry_direction):
    distances = {}

    q = deque([(doors[entry_direction], entry_direction, 0)])
    while q:
        pos, incoming, cost = q.popleft()
        state = (pos, incoming)

        if state in distances:
            continue

        distances[state] = cost

        if pos not in room:
            continue

        tile = room[pos]

        for (dc, dr), extra_cost in steps[tile][incoming].items():
            q.append(
                (
                    (pos[0] + dc, pos[1] + dr),
                    (-dc, -dr),
                    cost + extra_cost,
                )
            )

    exits = {}

    for (dc, dr), (c, r) in doors.items():
        exit_state = ((c + dc, r + dr), (-dc, -dr))

        if exit_state in distances:
            exits[(dc, dr)] = distances[exit_state]

    return exits


def build_steps(rooms, doors, previous_steps):
    return {
        name: {
            direction: flatten(room, doors, previous_steps, direction)
            for direction in DIRS
        }
        for name, room in rooms.items()
    }


def main() -> None:
    rec = {}
    mun = {}

    for section in sys.stdin.read().split('Room "')[1:]:
        name, *rows = section.split()

        room_size = len(rows[0])
        room_key = name[0]

        rec[room_key] = parse_room(rows[:room_size])
        mun[room_key] = parse_room(rows[room_size:])

    middle = room_size // 2

    doors = {
        (-1, 0): (0, middle),
        (1, 0): (2 * middle, middle),
        (0, -1): (middle, 0),
        (0, 1): (middle, 2 * middle),
    }

    # Initially, moving in any direction except the incoming
    # direction costs one step
    steps = {".": {inc: {out: 1 for out in DIRS if out != inc} for inc in DIRS}}

    # Process the mundane rooms, then repeatedly process the recursive rooms
    for room_set in [mun] + [rec] * 9:
        steps = build_steps(room_set, doors, steps)

    # Get the cost of travelling from left to right through room T.
    print(steps["T"][(-1, 0)][(1, 0)] - 1)


if __name__ == "__main__":
    main()
