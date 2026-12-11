__union LocationInstruction(Copyable, Writable):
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
    input: List[String],
) raises -> Dict[String, List[LocationInstruction]]:
    var location_instructions = Dict[String, List[LocationInstruction]]()
    for location_instruction in input:
        var location = String(location_instruction.split(" ")[0])
        if location not in location_instructions:
            location_instructions[location] = []
        location_instructions[location].append(
            LocationInstruction.parse(location_instruction)
        )
    return location_instructions^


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
