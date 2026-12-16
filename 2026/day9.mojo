# /usr/bin/env mojo
from std.collections import Set
from std.testing import assert_true

comptime LEFT: Int = 1
comptime RIGHT: Int = 2
comptime UP: Int = 4
comptime DOWN: Int = 8


def get_proper_trace(grid: List[List[String]], row: Int, col: Int) -> String:
    var opening: Int = 0
    if row - 1 >= 0 and grid[row - 1][col] != "#":
        opening |= UP
    if row + 1 < len(grid) and grid[row + 1][col] != "#":
        opening |= DOWN
    if col - 1 >= 0 and grid[row][col - 1] != "#":
        opening |= LEFT
    if col + 1 < len(grid[row]) and grid[row][col + 1] != "#":
        opening |= RIGHT
    comptime UP_DOWN = UP | DOWN
    comptime UP_LEFT = UP | LEFT
    comptime UP_RIGHT = UP | RIGHT
    comptime DOWN_LEFT = DOWN | LEFT
    comptime DOWN_RIGHT = DOWN | RIGHT
    comptime LEFT_RIGHT = LEFT | RIGHT
    var potentials = List[Tuple[String, Bool]]()
    if opening == UP_DOWN or (
        row - 1 >= 0
        and row + 1 < len(grid)
        and (
            grid[row - 1][col] == "F"
            or grid[row - 1][col] == "7"
            or grid[row - 1][col] == "|"
            or grid[row - 1][col] == "."
        )
        and (
            grid[row + 1][col] == "|"
            or grid[row + 1][col] == "L"
            or grid[row + 1][col] == "J"
            or grid[row + 1][col] == "."
        )
    ):
        potentials.append(
            Tuple("|", grid[row - 1][col] == "." or grid[row + 1][col] == ".")
        )
    if opening == UP_LEFT or (
        row - 1 >= 0
        and col - 1 >= 0
        and (
            grid[row - 1][col] == "F"
            or grid[row - 1][col] == "|"
            or grid[row - 1][col] == "7"
            or grid[row - 1][col] == "."
        )
        and (
            grid[row][col - 1] == "L"
            or grid[row][col - 1] == "F"
            or grid[row][col - 1] == "-"
            or grid[row][col - 1] == "."
        )
    ):
        potentials.append(
            Tuple("J", grid[row - 1][col] == "." or grid[row][col - 1] == ".")
        )
    if opening == UP_RIGHT or (
        row - 1 >= 0
        and col + 1 < len(grid[row])
        and (
            grid[row - 1][col] == "F"
            or grid[row - 1][col] == "|"
            or grid[row - 1][col] == "7"
            or grid[row - 1][col] == "."
        )
        and (
            grid[row][col + 1] == "J"
            or grid[row][col + 1] == "7"
            or grid[row][col + 1] == "-"
            or grid[row][col + 1] == "."
        )
    ):
        potentials.append(
            Tuple("L", grid[row - 1][col] == "." or grid[row][col + 1] == ".")
        )
    if opening == LEFT_RIGHT or (
        col - 1 >= 0
        and col + 1 < len(grid[row])
        and (
            grid[row][col - 1] == "L"
            or grid[row][col - 1] == "F"
            or grid[row][col - 1] == "-"
            or grid[row][col - 1] == "."
        )
        and (
            grid[row][col + 1] == "J"
            or grid[row][col + 1] == "7"
            or grid[row][col + 1] == "-"
            or grid[row][col + 1] == "."
        )
    ):
        potentials.append(
            Tuple("-", grid[row][col - 1] == "." or grid[row][col + 1] == ".")
        )
    if opening == DOWN_LEFT or (
        col - 1 >= 0
        and row + 1 < len(grid)
        and (
            grid[row + 1][col] == "|"
            or grid[row + 1][col] == "L"
            or grid[row + 1][col] == "J"
            or grid[row + 1][col] == "."
        )
        and (
            grid[row][col - 1] == "L"
            or grid[row][col - 1] == "F"
            or grid[row][col - 1] == "-"
            or grid[row][col - 1] == "."
        )
    ):
        potentials.append(
            Tuple("7", grid[row + 1][col] == "." or grid[row][col - 1] == ".")
        )
    if opening == DOWN_RIGHT or (
        col + 1 < len(grid[row])
        and row + 1 < len(grid)
        and (
            grid[row + 1][col] == "|"
            or grid[row + 1][col] == "L"
            or grid[row + 1][col] == "J"
            or grid[row + 1][col] == "."
        )
        and (
            grid[row][col + 1] == "J"
            or grid[row][col + 1] == "7"
            or grid[row][col + 1] == "-"
            or grid[row][col + 1] == "."
        )
    ):
        potentials.append(
            Tuple("F", grid[row + 1][col] == "." or grid[row][col + 1] == ".")
        )
    sort(
        potentials,
        lambda (a: Tuple[String, Bool], b: Tuple[String, Bool]) -> Bool: not a[
            1
        ],
    )
    if len(potentials) > 0 and (not potentials[0][1] or len(potentials) == 1):
        return potentials[0][0]
    return ""


comptime ABOVE = 1
comptime TO_RIGHT = 2
comptime BELOW = 3
comptime TO_LEFT = 4


def check_valid_connection(a: String, b: String, dir: Int) raises -> Bool:
    var directions: Dict[String, Set[Int]] = {
        "|": {ABOVE, BELOW},
        "-": {TO_RIGHT, TO_LEFT},
        "J": {TO_LEFT, ABOVE},
        "F": {TO_RIGHT, BELOW},
        "L": {ABOVE, TO_RIGHT},
        "7": {BELOW, TO_LEFT},
    }

    if dir not in directions[a]:
        return False
    for d2 in directions[b]:
        if dir == ABOVE and d2 == BELOW:
            return True
        if dir == TO_RIGHT and d2 == TO_LEFT:
            return True
        if dir == TO_LEFT and d2 == TO_RIGHT:
            return True
        if dir == BELOW and d2 == ABOVE:
            return True
    return False


comptime directions: Dict[String, Set[Tuple[Int, Int]]] = {
    "|": {(-1, 0), (1, 0)},
    "-": {(0, -1), (0, 1)},
    "L": {(-1, 0), (0, 1)},
    "J": {(-1, 0), (0, -1)},
    "7": {(1, 0), (0, -1)},
    "F": {(1, 0), (0, 1)},
}


def get_potential_traces(
    ref grid: List[List[String]],
    r: Int,
    c: Int,
    ref directions: Dict[String, Set[Tuple[Int, Int]]],
) raises -> List[String]:
    var openings: List[Int] = []
    if r - 1 >= 0 and (
        grid[r - 1][c] == "F" or grid[r - 1][c] == "|" or grid[r - 1][c] == "7"
    ):
        openings.append(ABOVE)
    if r + 1 < len(grid) and (
        grid[r + 1][c] == "J" or grid[r + 1][c] == "|" or grid[r + 1][c] == "L"
    ):
        openings.append(BELOW)
    if c - 1 >= 0 and (
        grid[r][c - 1] == "-" or grid[r][c - 1] == "F" or grid[r][c - 1] == "L"
    ):
        openings.append(TO_LEFT)
    if c + 1 < len(grid[0]) and (
        grid[r][c + 1] == "7" or grid[r][c + 1] == "-" or grid[r][c + 1] == "J"
    ):
        openings.append(TO_RIGHT)
    var traces_to_try = List[String]()
    if len(openings) == 2:
        if ABOVE in openings and BELOW in openings:
            traces_to_try.append("|")
        if ABOVE in openings and TO_LEFT in openings:
            traces_to_try.append("J")
        if TO_LEFT in openings and TO_RIGHT in openings:
            traces_to_try.append("-")
        if BELOW in openings and TO_RIGHT in openings:
            traces_to_try.append("F")
        if BELOW in openings and TO_LEFT in openings:
            traces_to_try.append("7")
        if ABOVE in openings and TO_RIGHT in openings:
            traces_to_try.append("L")
    if len(openings) == 1:
        var t = Tuple(0, 0)
        if openings[0] == TO_LEFT:
            t = Tuple(0, -1)
        if openings[0] == TO_RIGHT:
            t = Tuple(0, 1)
        if openings[0] == ABOVE:
            t = Tuple(-1, 0)
        if openings[0] == BELOW:
            t = Tuple(1, 0)
        for k in directions:
            var valid = True
            for d in directions[k]:
                var d_int = 0
                if d == (0, -1): d_int = TO_LEFT
                if d == (0, 1): d_int = TO_RIGHT
                if d == (-1, 0): d_int = ABOVE
                if d == (1, 0): d_int = BELOW
                if (
                    r + d[0] < 0
                    or r + d[0] >= len(grid)
                    or c + d[1] < 0
                    or c + d[1] >= len(grid[r])
                    or grid[r + d[0]][c + d[1]] == "#"
                    or (
                        grid[r + d[0]][c + d[1]] != "."
                        and grid[r + d[0]][c + d[1]] != "#"
                        and not check_valid_connection(
                            k, grid[r + d[0]][c + d[1]], d_int
                        )
                    )
                ):
                    valid = False
            if valid and t in directions[k]:
                traces_to_try.append(k)
    if len(openings) == 0:
        var dmg_traces = List[Tuple[Int, Int]]()
        if r - 1 >= 0 and (grid[r - 1][c] == "."):
            dmg_traces.append((-1, 0))
        if r + 1 < len(grid) and (grid[r + 1][c] == "."):
            dmg_traces.append((+1, 0))
        if c - 1 >= 0 and (grid[r][c - 1] == "."):
            dmg_traces.append((0, -1))
        if c + 1 < len(grid[0]) and (grid[r][c + 1] == "."):
            dmg_traces.append((0, +1))
        for i in range(len(dmg_traces)):
            for j in range(i + 1, len(dmg_traces)):
                for k in directions:
                    if (
                        dmg_traces[i] in directions[k]
                        and dmg_traces[j] in directions[k]
                    ):
                        traces_to_try.append(k)
    return traces_to_try^


def detect_small_loop(
    grid: List[List[String]],
    num_traces: Int,
    directions: Dict[String, Set[Tuple[Int, Int]]],
    r: Int, c: Int
) raises -> Bool:
    var visited = Set[Tuple[Int, Int]]()
    var curr = r, c
    var prev = r, c
    while len(visited) < num_traces:
        if curr in visited:
            return True
        if grid[curr[0]][curr[1]] == ".":
            break
        var offsets = directions[grid[curr[0]][curr[1]]].copy()
        var filter = filter(
            [
                (curr[0] + diff[0], curr[1] + diff[1])
                for diff in offsets
            ],
            lambda t -> Bool: t != prev,
        )
        var positions = List[Tuple[Int, Int]]()
        for p in filter^:
            positions.append(p)
        visited.add(curr)
        prev = curr
        curr = positions[0]
    return False


def wiggle(
    mut grid: List[List[String]],
    curr: Tuple[Int, Int],
    prev: Tuple[Int, Int],
    mut visited: Set[Tuple[Int, Int]],
    num_traces: Int,
    ref directions: Dict[String, Set[Tuple[Int, Int]]],
) raises -> Bool:
    print(len(visited), curr)
    var r = curr[0]
    var c = curr[1]
    if (r, c) in visited and len(visited) < num_traces:
        return False
    if (r, c) in visited and len(visited) == num_traces:
        return True
    var reset = Set[Tuple[Int, Int]]()
    while True:
        var changes = 0
        for r in range(len(grid)):
            for c in range(len(grid[r])):
                if grid[r][c] == ".":
                    var traces = get_potential_traces(grid, r, c, directions)
                    if len(traces) == 1:
                        grid[r][c] = traces[0]
                        reset.add((r, c))
                        changes += 1
        if changes == 0: break
    if grid[r][c] == ".":
        visited.add(curr)
        var potential_traces = get_potential_traces(grid, r, c, directions)
        for trace in potential_traces:
            ref offsets = directions[trace]
            var filtered = filter(
                [(r + diff[0], c + diff[1]) for diff in offsets],
                lambda t -> Bool: t != prev and t not in visited,
            )
            var positions = List[Tuple[Int, Int]]()
            for p in filtered^:
                positions.append(p)
            grid[r][c] = trace
            if len(positions) > 0 and wiggle(
                grid,
                positions[0],
                curr,
                visited,
                num_traces,
                directions,
            ):
                return True
        visited.remove(curr)
        grid[r][c] = "."
    else:
        var visited = visited.copy()
        var curr = curr
        var prev = prev
        while grid[curr[0]][curr[1]] != ".":
            if curr in visited and len(visited) < num_traces:
                return False
            if curr in visited:
                break
            var positions = List[Tuple[Int, Int]]()
            ref offsets = directions[grid[curr[0]][curr[1]]]
            var filtered = filter(
                [(curr[0] + diff[0], curr[1] + diff[1]) for diff in offsets],
                lambda t -> Bool: t != prev and t not in visited,
            )
            for p in filtered^:
                positions.append(p)
            visited.add(curr)
            prev = curr
            if len(positions) > 0:
                curr = positions[0]
            else:
                break
        if wiggle(grid, curr, prev, visited, num_traces, directions):
            return True
    for t in reset:
        grid[t[0]][t[1]] = "."
    return False

def check(grid: List[List[String]], num_traces: Int) raises -> Bool:
    ref directions = materialize[directions]()
    for r in range(len(grid)):
        for c in range(len(grid[r])):
            if grid[r][c] == ".": return False
            if grid[r][c] != "#":
                for d in directions[grid[r][c]]:
                    var d_int = 0
                    if d == (0, -1): d_int = TO_LEFT
                    if d == (0, 1): d_int = TO_RIGHT
                    if d == (-1, 0): d_int = ABOVE
                    if d == (1, 0): d_int = BELOW
                    if (
                        r + d[0] < 0
                        or r + d[0] >= len(grid)
                        or c + d[1] < 0
                        or c + d[1] >= len(grid[r])
                        or grid[r + d[0]][c + d[1]] == "#"
                        or (
                            grid[r + d[0]][c + d[1]] != "."
                            and grid[r + d[0]][c + d[1]] != "#"
                            and not check_valid_connection(
                                grid[r][c], grid[r + d[0]][c + d[1]], d_int
                            )
                        )
                    ):
                        return False
    return True

def get_group(ref grid: List[List[String]], mut groups: List[List[Int]], mut visited: Set[Tuple[Int, Int]], r: Int, c: Int, group_number: Int, mut end_points: Dict[Int, Set[Tuple[Int, Int]]]) raises:
    ref directions = materialize[directions]()
    groups[r][c] = group_number
    for t in directions[grid[r][c]]:
        var next = (r + t[0], c + t[1])
        if next not in visited and grid[next[0]][next[1]] != ".":
            visited.add(next)
            get_group(grid, groups, visited, next[0], next[1], group_number, end_points)
        if grid[next[0]][next[1]] == ".":
            if group_number not in end_points:
                end_points[group_number] = {}
            end_points[group_number].add(next)


def assign_groups(grid: List[List[String]], mut groups: List[List[Int]]) raises -> Dict[Int, Set[Tuple[Int, Int]]]:
    var visited = Set[Tuple[Int, Int]]()
    var end_points = Dict[Int, Set[Tuple[Int, Int]]]()
    var group_number = 1
    for r in range(len(grid)):
        for c in range(len(grid[r])):
            if grid[r][c] != "#" and grid[r][c] != "." and (r, c) not in visited:
                get_group(grid, groups, visited, r, c, group_number, end_points)
                group_number += 1
    return end_points^

def place_obvious(mut grid: List[List[String]], ref directions: Dict[String, Set[Tuple[Int, Int]]], r: Int, c: Int, mut changed: Set[Tuple[Int, Int]], mut visited: Set[Tuple[Int, Int]]) raises:
    visited.add((r, c))
    for diff in directions[grid[r][c]]:
        var new = (r + diff[0], c + diff[1])
        if grid[new[0]][new[1]] == ".":
            var possible = get_potential_traces(grid, new[0], new[1], directions)
            if len(possible) == 1:
                grid[new[0]][new[1]] = possible[0]
                changed.add((new[0], new[1]))
                place_obvious(grid, directions, new[0], new[1], changed, visited)
        elif new not in visited:
            var curr = new
            var prev = new
            while grid[curr[0]][curr[1]] != ".":
                var offsets = [(curr[0] + diff[0], curr[1] + diff[1]) for diff in directions[grid[curr[0]][curr[1]]]]
                var changed = False
                for offset in offsets:
                    if offset not in visited and offset != prev:
                        visited.add(curr)
                        prev = curr
                        curr = offset
                        changed = True
                        break
                if not changed: break
            place_obvious(grid, directions, new[0], new[1], changed, visited)

def main() raises:
    var input = open("./day9.output.txt", mode="r").read().splitlines()
    var grid = List[List[String]]()
    for s in input:
        var split = s.split("")
        var _ = split.pop()
        var _ = split.pop(0)
        var row = List[String]()
        for s in split:
            row.append(String(s))
        grid.append(row^)

    def trace_cost(s: String) raises -> Int:
        if s == "|":
            return 2
        if s == "-":
            return 3
        if s == "F":
            return 5
        if s == "7":
            return 7
        if s == "L":
            return 11
        if s == "J":
            return 13
        raise Error(s)

    def get_cost() raises {ref grid} -> Int:
        var cost = 0
        for r in range(len(grid)):
            for c in range(len(grid[r])):
                if grid[r][c] != "." and grid[r][c] != "#":
                    cost += trace_cost(grid[r][c]) * (1 + r + 1000 * c)
        return cost

    def part1() raises {ref grid}:
        while True:
            var changes = 0
            for r in range(len(grid)):
                for c in range(len(grid[r])):
                    if grid[r][c] == ".":
                        var trace = get_proper_trace(grid, r, c)
                        if trace != "":
                            grid[r][c] = trace
                            changes += 1
            if changes == 0:
                break

    part1()
    var cost = get_cost()
    print(cost)

    def get_num_traces() {ref grid} -> Int:
        var blockers = 0
        var damaged_traces = 0
        for r in range(len(grid)):
            for c in range(len(grid[r])):
                if grid[r][c] == "#":
                    blockers += 1
                if grid[r][c] == ".":
                    damaged_traces += 1
        return len(grid) * len(grid[0]) - blockers

    def get_dmg_traces() {ref grid} -> Set[Tuple[Int, Int]]:
        var s = Set[Tuple[Int, Int]]()
        for r in range(len(grid)):
            for c in range(len(grid[r])):
                if grid[r][c] == ".":
                    s.add((r, c))
        return s^
    var visited = Set[Tuple[Int, Int]]()
    var num_traces = get_num_traces()
    ref directions = materialize[directions]()
    # var _ = wiggle(grid, (0, 0), (0, 0), visited, num_traces, directions)
    # for row in grid:
    #     print("".join(row))

    def check_if_any_zero() raises {ref grid, ref directions} -> Bool:
        for r in range(len(grid)):
            for c in range(len(grid[r])):
                if grid[r][c] == ".":
                    var possible = get_potential_traces(grid, r, c, directions)
                    if len(possible) == 0:
                        return True
        return False
    def get_guarantees() raises {ref grid, ref directions, ref num_traces, ref check_if_any_zero}:
        var possible: Dict[Tuple[Int, Int], Set[String]] = {}
        for r in range(len(grid)):
            for c in range(len(grid[r])):
                if grid[r][c] == ".":
                    var traces = get_potential_traces(grid, r, c, directions)
                    for trace in traces:
                        grid[r][c] = trace
                        var reset = Set[Tuple[Int, Int]]()
                        var visited = Set[Tuple[Int, Int]]()
                        place_obvious(grid, directions, r, c, reset, visited)
                        if detect_small_loop(grid, num_traces, directions, r, c) or check_if_any_zero():
                            for t in reset:
                                grid[t[0]][t[1]] = "."
                            grid[r][c] = "."
                            continue
                        if (r, c) not in possible:
                            possible[(r, c)] = {}
                        possible[(r, c)].add(trace)
                        for t in reset:
                            grid[t[0]][t[1]] = "."
                        grid[r][c] = "."
        for t in possible:
            if len(possible[t]) == 1:
                grid[t[0]][t[1]] = List(possible[t])[0]
    get_guarantees()
    while True:
        var changes = 0
        for r in range(len(grid)):
            for c in range(len(grid[r])):
                if grid[r][c] == ".":
                    var traces = get_potential_traces(grid, r, c, directions)
                    if len(traces) == 1:
                        grid[r][c] = traces[0]
                        changes += 1
        if changes == 0:
            break
    get_guarantees()
    while True:
        var changes = 0
        for r in range(len(grid)):
            for c in range(len(grid[r])):
                if grid[r][c] == ".":
                    var traces = get_potential_traces(grid, r, c, directions)
                    if len(traces) == 1:
                        grid[r][c] = traces[0]
                        changes += 1
        if changes == 0:
            break
    print(check(grid, num_traces))
    with open("./day9.output.txt", mode="w") as f:
        for row in grid:
            f.write("".join(row))
            f.write("\n")
    var cost2 = get_cost()
    print(cost2)
    # 8811581857 too low
    # 8818499963