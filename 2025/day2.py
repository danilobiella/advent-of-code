def parse_input(s):
    ranges = s.strip().split(",")
    ranges = [x.split("-") for x in ranges]
    return [(int(x[0]), int(x[1])) for x in ranges]


def is_valid_first_part(n):
    digits = str(n)
    if len(digits) % 2 == 1:
        return True
    middle = len(digits) // 2
    return not digits[:middle] == digits[middle:]


def is_valid_second_part(n):
    digits = str(n)
    n_digits = len(digits)
    for i in range(1, n_digits // 2 + 1):
        if n_digits % i != 0:
            continue
        temp = digits[:i]
        if digits == temp * (n_digits // i):
            return False

    return True


def find_invalid(interval, filter_func):
    return [x for x in range(interval[0], interval[1] + 1) if not filter_func(x)]


with open("input/day2_input.txt") as f:
    input = f.read()

intervals = parse_input(input)

# Part 1
invalid = [find_invalid(interval, is_valid_first_part) for interval in intervals]
invalid = [x for y in invalid for x in y]
answer = sum(invalid)

print(f"Part 1 answer: {answer}")

# Part2
invalid = [find_invalid(interval, is_valid_second_part) for interval in intervals]
invalid = [x for y in invalid for x in y]
answer = sum(invalid)

print(f"Part 2 answer: {answer}")
