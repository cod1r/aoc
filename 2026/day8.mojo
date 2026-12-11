def main() raises:
    var input = open("./day8.input", mode="r").read().splitlines()
    var seed = String(input[0].split(": ")[1])
    var start = Int(input[1].split(": ")[1])
    var length = Int(input[2].split(": ")[1])
    var i = 0
    while seed.byte_length() < start + length:
        var add = String(
            unsafe_from_utf8=List(reversed(seed.as_bytes()[i : i + i + 1]))
        )
        seed = seed + add
        i += 1
    print(
        String(unsafe_from_utf8=seed.as_bytes()[start - 1 : start - 1 + length])
    )
    # 14142136 * (1 + 14142136) // 2 >= 100000000000000
    # literally just ran a for loop in a python repl until 14142136 satisfied the condition
    while seed.byte_length() < 14142136 * 2:
        var add = String(
            unsafe_from_utf8=List(reversed(seed.as_bytes()[i : i + i + 1]))
        )
        seed = seed + add
        i += 1
    var offset = seed.byte_length()
    while i < 14142136:
        if offset + i + i + 1 - i >= 100000000000000:
            var diff = 100000000000000 + start - offset
            print(String(unsafe_from_utf8=List(reversed(seed.as_bytes()[i : i + i + 1]))[diff - 1: diff + length - 1]))
        offset += i + i + 1 - i
        i += 1