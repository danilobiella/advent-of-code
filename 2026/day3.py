with open("input/day3_input_example.txt") as f:
    input_examples = f.read()

with open("input/day3_part2_input_example.txt") as f:
    input_examples_part2 = f.read()

with open("input/day3_input.txt") as f:
    input = f.read()

input_examples = [ex.split("\n") for ex in input_examples.strip().split("\n\n")]
input_examples = [(ex[:-1], int(ex[-1])) for ex in input_examples]

input_examples_part2 = [
    ex.split("\n") for ex in input_examples_part2.strip().split("\n\n")
]
input_examples_part2 = [(ex[:-1], int(ex[-1])) for ex in input_examples_part2]

input = input.strip().split("\n")

# Part 1

def make_count_squares_fn(check_fn):
    def count_squares(grid):
        n, m = len(grid), len(grid[0])
        count = 0
        for i in range(n):
            for j in range(m):
                if grid[i][j] == "#":
                    count += check_fn(i, j, n, m, grid)
        return count

    return count_squares


def check_for_aligned_squares(i, j, n, m, grid):
    count = 0
    for k in range(j + 1, m):
        if (
            grid[i][k] == "#"
            and i + k - j < n
            and grid[i + k - j][j] == "#"
            and grid[i + k - j][k] == "#"
        ):
            count += 1
    return count


count_aligned_squares = make_count_squares_fn(check_for_aligned_squares)

for grid, expected in input_examples:
    assert count_aligned_squares(grid) == expected, (
        f"Fail on {grid}. It returns {count_aligned_squares(grid)}, expected {expected}"
    )

print(f"Part1 solution: {count_aligned_squares(input)}")

# Part 2


def check_for_rotated_squares(i, j, n, m, grid):
    count = 0
    for k in range(j + 1, m):
        for w in range(i, n):
            if grid[w][k] == "#":
                x_diff = k - j
                y_diff = w - i
                is_bottom_left = (
                    i + x_diff < n
                    and j - y_diff >= 0
                    and grid[i + x_diff][j - y_diff] == "#"
                )
                is_bottom_right = (
                    i + x_diff + y_diff < n
                    and grid[i + x_diff + y_diff][j + x_diff - y_diff] == "#"
                )
                if is_bottom_left and is_bottom_right:
                    count += 1

    return count


count_rotated_squares = make_count_squares_fn(check_for_rotated_squares)


for grid, expected in input_examples_part2:
    assert count_rotated_squares(grid) == expected, (
        f"Fail on {grid}. It returns {count_rotated_squares(grid)}, expected {expected}"
    )

print(f"Part2 solution: {count_rotated_squares(input)}")
