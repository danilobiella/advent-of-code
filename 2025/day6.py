with open("input/day6_input.txt") as f:
    input = f.read()

rows = input.strip().split("\n")

# Part 1

numbers, operations = rows[:-1], rows[-1]
numbers = [list(map(int, n.split())) for n in numbers]
operations = operations.split()

total = 0
for i in range(len(numbers[0])):
    nums = [n[i] for n in numbers]
    if operations[i] == "+":
        total += sum(nums)
    elif operations[i] == "*":
        prod = 1
        for n in nums:
            prod *= n
        total += prod

print(f"Part 1 answer: {total}")

# Part 2

numbers, operations = rows[:-1], rows[-1]
operations = operations.split()

num_transpose = [
    [numbers[i][j] for i in range(len(numbers))] for j in range(len(numbers[0]))
]

i, j = 0, 0
total = 0
partial_sum = 0 if operations[0] == "+" else 1
while i < len(num_transpose) and j < len(operations):
    if all(c == " " for c in num_transpose[i]):
        i += 1
        total += partial_sum
        j += 1
        if operations[j] == "+":
            partial_sum = 0
        elif operations[j] == "*":
            partial_sum = 1
        else:
            raise ValueError("Invalid operation")
        continue

    num = int("".join(num_transpose[i]))
    i += 1

    if operations[j] == "+":
        partial_sum += num
    elif operations[j] == "*":
        partial_sum *= num

total += partial_sum

print(f"Part 2 answer: {total}")
