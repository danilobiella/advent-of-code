from collections import Counter
# from math import prod

with open("input/day2_input.txt") as f:
    input = f.read()

pattern = "roygbv"

programs = input.strip().split("\n")

# Part 1

program = programs[0]
print(f"program: {program}")

waypoints_pos = 0
program_pos = 0

count = 0
while program_pos < len(program):
    count += 1
    waypoints_pos += 1
    waypoints_pos %= len(pattern)

    if program[program_pos] == pattern[waypoints_pos]:
        program_pos += 1

print(f"Part1 solution: {count}")

# Part 2

def dist(x, y):
    for i, k in enumerate(pattern):
        if k == x:
            break
    count = 1
    j = i + 1
    while True:
        if j >= len(pattern):
            j = 0
        if pattern[j] == y:
            return count
        count += 1
        j += 1

def counter_empty(counter):
    for k, v in counter.items():
        if v != 0:
            return False
    return True

counter = Counter(program)

max_distance = 0
current_letter = pattern[0]
while True:
    distances = [(dist(current_letter, l), l) for l, n in counter.items() if n > 0]
    if not distances:
        break
    distances.sort()

    best = distances[-1]
    max_distance += best[0]
    max_distance += (counter[best[1]] - 1) * 6
    
    current_letter = best[1]
    counter[best[1]] = 0

print(f"Part2 solution: {max_distance}")
