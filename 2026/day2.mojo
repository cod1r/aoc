def main() raises:
    var file_handle = open("./day2.input", mode="r")
    var chars = file_handle.read().strip().as_bytes()
    var roygbv: List = ["r", "o", "y", "g", "b", "v"]
    var prev_color = "r"
    var dist = 0
    for char_byte in chars:
        var char = chr(Int(char_byte))
        var prev_index = roygbv.index(prev_color)
        var index_of_char = roygbv.index(char)
        if prev_index > index_of_char or prev_index < index_of_char:
            dist += (len(roygbv) + index_of_char - prev_index) % len(roygbv)
        else:
            dist += len(roygbv)
        prev_color = char
    print(dist)
    var counts = Dict[String, Int]()
    for char_byte in chars:
        var char = chr(Int(char_byte))
        counts.setdefault(char, 0) += 1
    var dist2 = 0
    var prev_color2 = "r"
    for _ in range(len(chars)):
        var prev_index = roygbv.index(prev_color2)
        var next = Tuple[String, Int]("", 0)
        for c in counts.keys():
            if counts[c] > 0:
                var idx_of_next_chr = roygbv.index(c)
                if prev_index > idx_of_next_chr or prev_index < idx_of_next_chr:
                    var dist = (
                        len(roygbv) + idx_of_next_chr - prev_index
                    ) % len(roygbv)
                    if dist > next[1]:
                        next = Tuple[String, Int](c, dist)
                else:
                    var dist = len(roygbv)
                    if dist > next[1]:
                        next = Tuple[String, Int](c, dist)
        prev_color2 = next[0]
        counts[next[0]] -= 1
        dist2 += next[1]
    print(dist2)
