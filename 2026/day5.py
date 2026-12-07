from collections import defaultdict
import sys

sys.setrecursionlimit(10**6)

with open("input/day5_input_example.txt") as f:
    input_examples_raw = f.read()

with open("input/day5_input.txt") as f:
    input_raw = f.read()

input_example = input_examples_raw.strip().split(" ")
input = input_raw.strip().split(" ")


def apply(button: str, display: int) -> int:
    if button[0] != "[":
        raise ValueError("invalid pattern")

    if button == "[oct]":
        return int(str(oct(display))[2:])

    if button == "[bksp]":
        return int(str(display)[:-1]) if len(str(display)) > 1 else 0

    if button[1] == "*":
        return display * int(button[2])

    if button[1] == "/":
        return display // int(button[2])

    if button[2:4] == "->":
        return int("".join(str(display).replace(button[1], button[4])))

    if button[2] == "]":
        return display * 10 + int(button[1])

    raise ValueError("Invalid pattern")


assert apply("[oct]", 10) == 12
assert apply("[oct]", 26) == 32

assert apply("[bksp]", 26) == 2
assert apply("[bksp]", 100) == 10
assert apply("[bksp]", 2) == 0

assert apply("[*2]", 2) == 4
assert apply("[*2]", 0) == 0

assert apply("[/2]", 2) == 1
assert apply("[/2]", 0) == 0
assert apply("[/3]", 10) == 3
assert apply("[/2]", 11) == 5

assert apply("[2->3]", 2) == 3
assert apply("[2->3]", 23) == 33
assert apply("[2->3]", 212) == 313
assert apply("[2->3]", 4) == 4

assert apply("[2]", 0) == 2
assert apply("[2]", 1) == 12
assert apply("[4]", 4) == 44

# Part 1


def solve(input: list[str]):
    done = defaultdict(int)

    def find(buttons: list[str], display: int, i: int, pressed: list[str]):
        done[display] = pressed

        if len(pressed) == 3:
            return

        for j, b in enumerate(buttons):
            find(buttons, apply(b, display), j, pressed + [b])

        return

    find(input, 0, 0, [])

    for display, pressed in sorted(done.items()):
        print(f"{display} {'->'.join(pressed)}")

    return sum(done.keys())


assert solve(input_example) == 4268

print(f"Part1 solution: {solve(input)}")

# Part 2


def solve2(input: list[str]):
    done = defaultdict(int)

    def find(buttons: list[str], display: int, i: int, pressed: list[str]):
        if display in done:
            return

        if len(str(display)) > 4:
            return

        done[display] = pressed

        for j, b in enumerate(buttons):
            find(buttons, apply(b, display), j, pressed + [b])

        return

    find(input, 0, 0, [])

    return sum(done.keys())


assert solve2(input_example) == 35332647

print(f"Part2 solution: {solve2(input)}")
