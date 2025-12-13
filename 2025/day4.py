def parse_input(input):
    grid = input.strip().split("\n")
    return [[1 if c == "@" else 0 for c in row] for row in grid]


def count_neigh(i, j):
    count = 0
    for di in [-1, 0, 1]:
        for dj in [-1, 0, 1]:
            if di == 0 and dj == 0:
                continue
            ni, nj = i + di, j + dj
            if ni < 0 or nj < 0 or ni >= n or nj >= m:
                continue
            count += grid[ni][nj]
    return count


with open("input/day4_input.txt") as f:
    input = f.read()


grid = parse_input(input)
n = len(grid)
m = len(grid[0])

# Part 1
ans = 0
for i in range(n):
    for j in range(m):
        if grid[i][j] == 1:
            c = count_neigh(i, j)
            if c < 4:
                ans += 1

print(f"Part 1 answer: {ans}")

# Part 1

print(grid)
ans = 0
while True:
    converge = True
    for i in range(n):
        for j in range(m):
            if grid[i][j] == 1:
                c = count_neigh(i, j)
                if c < 4:
                    ans += 1
                    grid[i][j] = 0
                    converge = False
    if converge:
        break 

print(f"Part 2 answer: {ans}")

