from std.collections import Set
from std.sys import exit
from std.testing import assert_true


def find_least_weight(stack: Set[Tuple[Int, Int]]) -> Tuple[Int, Int]:
    var least = Int.max
    var least_tuple = Tuple(0, 0)
    for t in stack:
        if t[1] < least:
            least_tuple = t
            least = t[1]
    return least_tuple


def dikjstras(a: Int, b: Int, graph: Dict[Int, Set[Int]]) raises -> Int:
    var stack: Set[Tuple[Int, Int]] = {}
    var visited: Set[Int] = {}
    stack.add(Tuple(a, 0))
    while len(stack) > 0:
        var t = find_least_weight(stack)
        stack.remove(t)
        ref connections = graph[t[0]]
        if t[0] == b:
            return t[1]
        visited.add(t[0])
        for connection in connections:
            if connection in visited:
                continue
            stack.add(Tuple(connection, t[1] + 1))
    return Int.max


def construct_dist_graph(
    graph: Dict[Int, Set[Int]]
) raises -> Dict[Tuple[Int, Int], Int]:
    var dist_graph = Dict[Tuple[Int, Int], Int]()
    for id in graph.keys():
        if len(graph[id]) == 2:
            for id2 in graph.keys():
                if id != id2 and Tuple(id, id2) not in dist_graph:
                    var tuple = Tuple(id, id2)
                    var tuple2 = Tuple(id2, id)
                    var min_dist = dikjstras(id, id2, graph)
                    var min_dist2 = dikjstras(id2, id, graph)
                    assert_true(
                        min_dist == min_dist2,
                        "{} {} {} {}".format(id, id2, min_dist, min_dist2),
                    )
                    dist_graph[tuple] = min_dist
                    dist_graph[tuple2] = min_dist
    return dist_graph^


def attempt_build_grid(
    mut grid: List[List[Int]], graph: Dict[Int, Set[Int]]
) raises -> Bool:
    var already_used = Set[Int]()
    for i in range(len(grid)):
        for j in range(len(grid[i])):
            if grid[i][j] != 0:
                already_used.add(grid[i][j])
    while True:
        for i in range(len(grid)):
            for j in range(len(grid[i])):
                var neighbors: Set[Int] = {}
                var zero_count = 0
                if j - 1 >= 0:
                    if grid[i][j - 1] == 0:
                        zero_count += 1
                    if grid[i][j - 1] != 0:
                        neighbors.add(grid[i][j - 1])
                if i + 1 < len(grid):
                    if grid[i + 1][j] == 0:
                        zero_count += 1
                    if grid[i + 1][j] != 0:
                        neighbors.add(grid[i + 1][j])
                if i - 1 >= 0:
                    if grid[i - 1][j] == 0:
                        zero_count += 1
                    if grid[i - 1][j] != 0:
                        neighbors.add(grid[i - 1][j])
                if j + 1 < len(grid[i]):
                    if grid[i][j + 1] == 0:
                        zero_count += 1
                    if grid[i][j + 1] != 0:
                        neighbors.add(grid[i][j + 1])
                if len(neighbors) > 1 and grid[i][j] == 0:
                    for id in graph:
                        var has_neigh_count = 0
                        for conn in graph[id]:
                            if conn in neighbors:
                                has_neigh_count += 1
                        if (
                            has_neigh_count == len(neighbors)
                            and id not in already_used
                        ):
                            grid[i][j] = id
                            already_used.add(id)
                            break
                elif zero_count == 1:
                    var diff = List(graph[grid[i][j]] - neighbors)
                    if len(diff) > 1:
                        return False
                    if diff[0] not in already_used:
                        already_used.add(diff[0])
                        if j - 1 >= 0 and grid[i][j - 1] == 0:
                            grid[i][j - 1] = diff[0]
                        if j + 1 < len(grid[i]) and grid[i][j + 1] == 0:
                            grid[i][j + 1] = diff[0]
                        if i - 1 >= 0 and grid[i - 1][j] == 0:
                            grid[i - 1][j] = diff[0]
                        if i + 1 < len(grid) and grid[i + 1][j] == 0:
                            grid[i + 1][j] = diff[0]
        var done = True
        for i in range(len(grid)):
            for j in range(len(grid[i])):
                var id = grid[i][j]
                if id == 0:
                    done = False
                    continue
                if i + 1 < len(grid):
                    if grid[i + 1][j] not in graph[id] and grid[i + 1][j] != 0:
                        return False
                if i - 1 >= 0:
                    if grid[i - 1][j] not in graph[id] and grid[i - 1][j] != 0:
                        return False
                if j + 1 < len(grid[i]):
                    if grid[i][j + 1] not in graph[id] and grid[i][j + 1] != 0:
                        return False
                if j - 1 >= 0:
                    if grid[i][j - 1] not in graph[id] and grid[i][j - 1] != 0:
                        return False
        if done:
            break
    for i in range(len(grid)):
        for j in range(len(grid[i])):
            if i + 1 < len(grid):
                if grid[i + 1][j] not in graph[grid[i][j]]:
                    return False
            if i - 1 >= 0:
                if grid[i - 1][j] not in graph[grid[i][j]]:
                    return False
            if j + 1 < len(grid[i]):
                if grid[i][j + 1] not in graph[grid[i][j]]:
                    return False
            if j - 1 >= 0:
                if grid[i][j - 1] not in graph[grid[i][j]]:
                    return False
    return True


def main() raises:
    # in AOC page, the coordinates given are x,y but I do y,x
    var correct_1 = Tuple(30, 47)
    var correct_2 = Tuple(59, 29)
    var correct_3 = Tuple(35, 56)
    # var correct_1 = Tuple(20, 11)
    # var correct_2 = Tuple(22, 10)
    # var correct_3 = Tuple(20, 12)
    var target = 2026
    # var target = 7
    var fh = open("./day6.input", mode="r")
    var input = fh.read()
    var graph = Dict[Int, Set[Int]]()
    for line in input.split():
        match line.split("-"):
            case [id, connections]:
                var int_id = Int(id)
                if int_id not in graph:
                    graph[int_id] = {}
                for connection in connections.split(","):
                    var int_connection = Int(connection)
                    if int_connection not in graph:
                        graph[int_connection] = {}
                    graph[Int(connection)].add(int_id)
                    graph[int_id].add(Int(connection))
            case _:
                pass
    var dist_graph = construct_dist_graph(graph)
    var corners: List[Int] = []
    for id in graph.keys():
        assert_true(
            len(graph[id]) == 2 or len(graph[id]) == 4 or len(graph[id]) == 3
        )
        if len(graph[id]) == 2:
            corners.append(id)
    var center_id = 0
    for id_g in graph:
        if id_g not in corners:
            if (
                dist_graph[Tuple(corners[0], id_g)]
                == dist_graph[Tuple(corners[1], id_g)]
                == dist_graph[Tuple(corners[2], id_g)]
                == dist_graph[Tuple(corners[3], id_g)]
            ):
                center_id = id_g
    print(center_id)
    # it's guaranteed to be a **square** grid
    var square_length = Int.max
    for i in range(4):
        for j in range(i + 1, 4):
            square_length = min(
                square_length, dist_graph[Tuple(corners[i], corners[j])]
            )
    var grid = List[List[Int]](
        length=square_length + 1,
        fill=List[Int](length=square_length + 1, fill=0),
    )
    # no need to subtract 1 from square_length because it's already -1 from the actual length
    grid[0][0] = corners[0]
    for c in corners[1:]:
        if dist_graph[Tuple(corners[0], c)] > square_length:
            grid[square_length][square_length] = c
            var others = List(
                filter(
                    corners,
                    lambda (c2: Int) -> Bool: c2 != corners.copy()[0]
                    and c2 != c,
                )
            )
            assert_true(len(others) == 2)
            grid[square_length][0] = others[0]
            grid[0][square_length] = others[1]
    grid[square_length // 2][square_length // 2] = center_id
    var pair_of_neighs = List(graph[corners[0]])

    def flip_grid_horizontal() {ref grid}:
        for i in range(len(grid)):
            grid[i] = List(reversed(grid[i]))

    def flip_grid_vertical() {ref grid}:
        grid = List(reversed(grid))

    def rotate_grid_ccw() {ref grid}:
        var old_grid = grid.copy()
        for j in range(len(grid[0]) - 1, -1, -1):
            for i in range(len(grid)):
                grid[len(grid[0]) - 1 - j][i] = old_grid[i][j]

    def rotate_grid_cw() {ref flip_grid_vertical, ref rotate_grid_ccw}:
        flip_grid_vertical()
        rotate_grid_ccw()
        flip_grid_vertical()

    def convert_2026_coords_from_offset() raises {
        ref grid,
        ref flip_grid_horizontal,
        ref flip_grid_vertical,
        ref rotate_grid_ccw,
        ref rotate_grid_cw,
        ref target,
        ref correct_1,
        ref correct_2,
        ref correct_3,
    }:
        var t_2026 = Tuple(0, 0)
        var t_1 = Tuple(0, 0)
        var t_2 = Tuple(0, 0)
        var t_3 = Tuple(0, 0)

        def get_positions() {
            ref grid, ref t_2026, ref t_1, ref t_2, ref t_3, ref target
        }:
            for i in range(len(grid)):
                for j in range(len(grid[i])):
                    if grid[i][j] == target:
                        t_2026 = Tuple(i, j)
                    if grid[i][j] == 1:
                        t_1 = Tuple(i, j)
                    if grid[i][j] == 2:
                        t_2 = Tuple(i, j)
                    if grid[i][j] == 3:
                        t_3 = Tuple(i, j)

        var old_grid = grid.copy()
        for _ in range(4):
            rotate_grid_cw()
            get_positions()
            if (
                t_1[0] - t_2[0] == correct_1[0] - correct_2[0]
                and t_1[1] - t_2[1] == correct_1[1] - correct_2[1]
                and t_1[0] - t_3[0] == correct_1[0] - correct_3[0]
                and t_1[1] - t_3[1] == correct_1[1] - correct_3[1]
            ):
                var diff = Tuple(t_2026[0] - t_1[0], t_2026[1] - t_1[1])
                print(correct_1[1] + diff[1], correct_1[0] + diff[0])
        grid = old_grid.copy()
        flip_grid_horizontal()
        for _ in range(4):
            rotate_grid_cw()
            get_positions()
            if (
                t_1[0] - t_2[0] == correct_1[0] - correct_2[0]
                and t_1[1] - t_2[1] == correct_1[1] - correct_2[1]
                and t_1[0] - t_3[0] == correct_1[0] - correct_3[0]
                and t_1[1] - t_3[1] == correct_1[1] - correct_3[1]
            ):
                var diff = Tuple(t_2026[0] - t_1[0], t_2026[1] - t_1[1])
                print(correct_1[1] + diff[1], correct_1[0] + diff[0])
        grid = old_grid.copy()
        flip_grid_vertical()
        for _ in range(4):
            rotate_grid_cw()
            get_positions()
            if (
                t_1[0] - t_2[0] == correct_1[0] - correct_2[0]
                and t_1[1] - t_2[1] == correct_1[1] - correct_2[1]
                and t_1[0] - t_3[0] == correct_1[0] - correct_3[0]
                and t_1[1] - t_3[1] == correct_1[1] - correct_3[1]
            ):
                var diff = Tuple(t_2026[0] - t_1[0], t_2026[1] - t_1[1])
                print(correct_1[1] + diff[1], correct_1[0] + diff[0])

    grid[1][0] = pair_of_neighs[0]
    grid[0][1] = pair_of_neighs[1]
    if attempt_build_grid(grid, graph):
        convert_2026_coords_from_offset()
    grid[1][0] = pair_of_neighs[1]
    grid[0][1] = pair_of_neighs[0]
    if attempt_build_grid(grid, graph):
        convert_2026_coords_from_offset()
    # 1245 RIGHT!!
    # 1322 too high
    # 117 too low
    # 271 too low
    # 1528 nope
    # 633 nope
    # 1004
