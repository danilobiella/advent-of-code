from collections import defaultdict
from math import prod

with open("input/day1_input.txt") as f:
    input = f.read()

l = [int(x) for x in input.strip().split("\n")]

counts = defaultdict(int)
for n in l:
    counts[n] += 1

counts = [(c, n) for n, c in counts.items()]
counts.sort()

# Part 1

ans1 = prod([x[1] for x in counts[-3:]])
print(f"Part1 solution: {ans1}")

# Part 2

ans2 = prod([x[1] for x in counts[:3]])
print(f"Part2 solution: {ans2}")
