with open("input/day1_input.txt") as f:
    input = f.read()

rotations = [(-1 if x[0] == "L" else 1) * int(x[1:]) for x in input.strip().split("\n")]

# Part 1

count = 0
curr_rotation = 50
for rot in rotations:
    curr_rotation = (curr_rotation + rot) % 100
    if curr_rotation == 0:
        count += 1

print(f"count: {count}")

# Part 2

count = 0
curr_rotation = 50
for rot in rotations:
    while rot != 0:
        r = 1 if rot > 0 else -1
        curr_rotation = (curr_rotation + r) % 100
        rot -= r

        if curr_rotation == 0:
            count += 1

print(f"count: {count}")
