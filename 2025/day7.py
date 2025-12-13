from collections import deque


class State:
    def __init__(self, manifold):
        self.manifold = [list(row) for row in manifold]
        x_pos_start = [i for i, x in enumerate(manifold[0]) if x == "S"][0]
        self.frontier = deque([(x_pos_start, 0)])

    def __repr__(self):
        string = ""
        for row in self.manifold:
            string += "".join(row) + "\n"
        string += f"\nFrontier: {self.frontier}"
        return string


def step(state: State) -> int:
    x, y = state.frontier.popleft()
    y += 1
    if y >= len(state.manifold):
        return 0
    match state.manifold[y][x]:
        case ".":
            state.manifold[y][x] = "|"
            state.frontier.append((x, y))
            return 0
        case "^":
            state.manifold[y][x - 1] = "|"
            state.manifold[y][x + 1] = "|"
            state.frontier.extend([(x - 1, y), (x + 1, y)])
            return 1
        case "|":
            return 0
        case _:
            raise ValueError("Hit invalid cell")


with open("input/day7_input.txt") as f:
    input = f.read()

# Part 1

manifold = input.strip().split("\n")
state = State(manifold)
ans = 0
while state.frontier:
    ans += step(state)

print(f"Part 1 answer: {ans}")

# Part 2

memo = {}
def dfs(x, y):
    if (x, y) in memo:
        return memo[(x, y)]

    if y >= len(manifold):
        return 1

    if manifold[y][x] == "^":
        res = dfs(x - 1, y) + dfs(x + 1, y)
    elif manifold[y][x] == ".":
        res = dfs(x, y + 1)

    memo[(x, y)] = res

    return res


ans = dfs(manifold[0].index("S"), 1)
print(f"Part 2 answer: {ans}")
