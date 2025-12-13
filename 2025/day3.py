with open("input/day3_input.txt") as f:
    input = f.read()


def argmax(values):
    return max(enumerate(values), key=lambda x: x[1])[0]


def find_best(bank, n):
    bank = [int(d) for d in bank]
    ans = []
    for i in range(n - 1):
        idx = argmax(bank[: -n + i + 1])
        ans.append(bank[idx] * 10 ** (n - i - 1))
        bank = bank[idx + 1 :]
    ans.append(max(bank))
    return sum(ans)


# Part 1
banks = input.strip().split("\n")
bests = [find_best(bank, 2) for bank in banks]
answer = sum(bests)

print(f"Part 1 answer: {answer}")

# Part 1
banks = input.strip().split("\n")
bests = [find_best(bank, 12) for bank in banks]
answer = sum(bests)

print(f"Part 2 answer: {answer}")
