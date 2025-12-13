from functools import reduce


def parse_input(input):
    ids, available = input.strip().split("\n\n")
    ids = [tuple(map(int, x.split("-"))) for x in ids.split("\n")]
    available = [int(x) for x in available.split("\n")]
    return ids, available


def is_in(x, interval):
    if interval[0] <= x <= interval[1]:
        return True
    return False


with open("input/day5_input.txt") as f:
    input = f.read()

ids, available = parse_input(input)

# Part 1
fresh = [a for a in available if any(is_in(a, i) for i in ids)]
ans = len(fresh)

print(f"Part 1 answer: {ans}")

# Part 2


def add_to_collection(collection, new):
    res = []
    for i in range(len(collection)):
        if new[1] < collection[i][0]:
            res.append(new)
            res.extend(collection[i:])
            return res

        if new[0] > collection[i][1]:
            res.append(collection[i])
            continue

        new = (min(collection[i][0], new[0]), max(collection[i][1], new[1]))

    res.append(new)
    return res


reduced_ids = reduce(add_to_collection, ids, [])

ans = sum(i[1] - i[0] + 1 for i in reduced_ids)

print(f"Part 2 answer: {ans}")
