from std.collections import Deque, Set
from std.testing import assert_true


__union LocationInstruction(Copyable, Equatable, ImplicitlyCopyable, Writable):
    case Delta(Int, Int, String)
    case Location(Int, Int)
    case Between(String, String)

    @staticmethod
    def parse(label: StringSpan) raises -> Self:
        var parts = label.split(" ")
        if len(parts) == 6:
            return .Between(String(parts[3]), String(parts[5]))
        else:
            if parts[2] == "at":
                var [x, y] = parts[3].split(",")
                return .Location(Int(x), Int(y))
            else:
                var [dx, dy] = parts[2].split(",")
                return .Delta(Int(dx), Int(dy), String(parts[4]))


def resolve_location(
    location: String, location_instructions: Dict[String, LocationInstruction]
) raises -> Tuple[Int, Int]:
    match location_instructions[location]:
        case .Delta(dx, dy, from_location):
            match resolve_location(from_location, location_instructions):
                case [x, y]:
                    return Tuple(dx + x, dy + y)
                case _:
                    raise Error(
                        "Delta result not matched correctly {}".format(
                            location_instructions[location]
                        )
                    )
        case .Between(location_a, location_b):
            var a = resolve_location(location_a, location_instructions)
            var b = resolve_location(location_b, location_instructions)
            match [a, b]:
                case [[ax, ay], [bx, by]]:
                    return Tuple((ax + bx) // 2, (ay + by) // 2)
                case _:
                    raise Error(
                        "Between result not matched correctly {}".format(
                            location_instructions[location]
                        )
                    )
        case .Location(x, y):
            return Tuple(x, y)


def build_better_location_instructions(
    input: List[StringSpan[_]],
) raises -> Dict[String, List[LocationInstruction]]:
    var location_instructions = Dict[String, List[LocationInstruction]]()
    for location_instruction in input:
        var location = String(location_instruction.split(" ")[0])
        if location not in location_instructions:
            location_instructions[location] = []
        var parsed = LocationInstruction.parse(location_instruction)
        if parsed in location_instructions[location]:
            raise Error("should only be one location")
        location_instructions[location].append(parsed)
    return location_instructions^


def related_graph(
    location_instructions: Dict[String, List[LocationInstruction]]
) raises -> Dict[String, Set[String]]:
    var related: Dict[String, Set[String]] = {}
    for k in location_instructions:
        if k not in related:
            related[k] = {}
        for inst in location_instructions[k]:
            match inst:
                case .Delta(_, _, from_location):
                    if from_location not in related:
                        related[from_location] = {}
                    related[k].add(from_location)
                    related[from_location].add(k)
                case .Between(a, b):
                    if a not in related:
                        related[a] = {}
                    if b not in related:
                        related[b] = {}
                    related[k].add(b)
                    related[k].add(a)
                    related[a].add(k)
                    related[b].add(k)
                case .Location(_, _):
                    pass
    return related^

def update_equal(mut equal: Dict[String, Set[String]], related: Dict[String, Set[String]]) raises:
    if len(equal) == 0:
        for k in related:
            equal[k] = {}
    for k in equal:
        var equals = equal[k].copy().union({k})
        var oldlen = 0
        while oldlen < len(equals):
            oldlen = len(equals)
            for equal_k in equals:
                equals.update(equal[equal_k])
        equal[k] = equals^

def search(
    location: String,
    location_instructions: Dict[String, List[LocationInstruction]],
    mut known_locations: Dict[String, Tuple[Int, Int]],
    mut equal: Dict[String, Set[String]],
    ref related: Dict[String, Set[String]],
) raises -> Tuple[Int, Int]:
    while True:
        update_equal(equal, related)
        var oldlen = len(known_locations)
        for k in location_instructions:
            for inst in location_instructions[k]:
                match inst:
                    case .Delta(dx, dy, from_location):
                        if k in known_locations:
                            var k_loc = known_locations[k]
                            known_locations[from_location] = Tuple(
                                k_loc[0] - dx, k_loc[1] - dy
                            )
                        if from_location in known_locations:
                            var from_loc = known_locations[from_location]
                            known_locations[k] = Tuple(
                                from_loc[0] + dx, from_loc[1] + dy
                            )
                        for k2 in location_instructions:
                            for inst in location_instructions[k2]:
                                match inst:
                                    case .Delta(dx2, dy2, from_location2):
                                        if from_location2 == from_location and dx2 == dx and dy2 == dy and k != k2:
                                            equal[k].add(k2)
                                            equal[k2].add(k)
                                    case _: pass
                    case .Between(a, b):
                        for k2 in location_instructions:
                            for inst in location_instructions[k2]:
                                match inst:
                                    case .Between(a2, b2):
                                        var all_together: List[String] = [a, b, k, a2, b2, k2]
                                        sort(all_together)
                                        var i = 0
                                        while i < len(all_together) - 1:
                                            if all_together[i] == all_together[i + 1]:
                                                var _ = all_together.pop(i)
                                                var _ = all_together.pop(i)
                                                continue
                                            i += 1
                                        if len(all_together) == 2:
                                            if all_together[0] in known_locations and all_together[1] not in known_locations:
                                                known_locations[all_together[1]] = known_locations[all_together[0]]
                                            if all_together[1] in known_locations and all_together[0] not in known_locations:
                                                known_locations[all_together[0]] = known_locations[all_together[1]]
                                            equal[all_together[0]].add(all_together[1])
                                            equal[all_together[1]].add(all_together[0])
                                    case _:
                                        pass
                        for equal_k in equal[k]:
                            if equal_k in known_locations:
                                known_locations[k] = known_locations[equal_k]
                            if k in known_locations:
                                known_locations[equal_k] = known_locations[k]
                        for equal_a in equal[a]:
                            if equal_a in known_locations:
                                known_locations[a] = known_locations[equal_a]
                            if a in known_locations:
                                known_locations[equal_a] = known_locations[a]
                        for equal_b in equal[b]:
                            if equal_b in known_locations:
                                known_locations[b] = known_locations[equal_b]
                            if b in known_locations:
                                known_locations[equal_b] = known_locations[b]
                        var all_equal_a = equal[a].copy()
                        var all_equal_b = equal[b].copy()
                        var all_equal_k = equal[k].copy()
                        for equal_a in all_equal_a:
                            for equal_b in all_equal_b:
                                for equal_k in all_equal_k:
                                    if equal_a in known_locations and equal_b in known_locations:
                                        var at = known_locations[equal_a]
                                        var bt = known_locations[equal_b]
                                        known_locations[equal_k] = Tuple(
                                            (at[0] + bt[0]) // 2, (at[1] + bt[1]) // 2
                                        )
                                    if (
                                        equal_a in known_locations
                                        and equal_k in known_locations
                                        and equal_b not in known_locations
                                    ):
                                        var at = known_locations[equal_a]
                                        var kt = known_locations[equal_k]
                                        var bx = kt[0] * 2 - at[0]
                                        var by = kt[1] * 2 - at[1]
                                        known_locations[equal_b] = Tuple(bx, by)
                                    if (
                                        equal_b in known_locations
                                        and equal_k in known_locations
                                        and equal_a not in known_locations
                                    ):
                                        var bt = known_locations[equal_b]
                                        var kt = known_locations[equal_k]
                                        var ax = kt[0] * 2 - bt[0]
                                        var ay = kt[1] * 2 - bt[1]
                                        known_locations[equal_a] = Tuple(ax, ay)
                    case .Location(x, y):
                        pass
        if location in known_locations:
            break
        if oldlen == len(known_locations):
            print(oldlen)
            return Tuple(0, 0)
    return known_locations[location]


def get_known_locations(
    location_instructions: Dict[String, List[LocationInstruction]]
) raises -> Dict[String, Tuple[Int, Int]]:
    var known = Dict[String, Tuple[Int, Int]]()
    for k in location_instructions:
        for inst in location_instructions[k]:
            match inst:
                case .Location(x, y):
                    known[k] = Tuple(x, y)
                case _:
                    pass
    return known^

def traverse_related(location: String, related: Dict[String, Set[String]], mut visited: Set[String], known_locations: Dict[String, Tuple[Int, Int]]) raises:
    if location in visited: return
    print(location, related[location], location in known_locations, [rel in known_locations for rel in related[location]])
    visited.add(location)
    for rel in related[location]:
        traverse_related(rel, related, visited, known_locations)

def main() raises:
    var input = open("./day7.input", mode="r").read().splitlines()
    var location_instructions = {
        String(location_instruction.split(" ")[0]): LocationInstruction.parse(
            location_instruction
        )
        for location_instruction in input
    }
    var location_of_shoval = resolve_location("SHOVEL", location_instructions)
    print(location_of_shoval)
    var better_location_instructions = build_better_location_instructions(input)
    var related = related_graph(better_location_instructions)
    var known_locations = get_known_locations(better_location_instructions)
    var equal = Dict[String, Set[String]]()
    var pos = search(
        "X",
        better_location_instructions,
        known_locations,
        equal,
        related,
    )
    var not_solved = Set(List(related.keys())) - Set(List(known_locations.keys()))
    for k in not_solved:
        print(k, related[k], [rel in known_locations for rel in related[k]])
    for k in equal:
        for loc in equal[k]:
            if loc not in known_locations and k != loc and k in known_locations:
                print(k, loc)
    print(equal["BT"])