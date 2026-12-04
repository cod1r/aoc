def check(s: String, line: String) -> Bool:
    if s == "":
        return False
    var multiple = len(line.bytes()) / len(s.bytes()) + 1
    var new_s = s * multiple
    for i in range(len(line.bytes())):
        if String(line[byte=i]) != "?" and String(line[byte=i]) != String(
            new_s[byte=i]
        ):
            return False
    return True


def search_inner(set: List[String], mut curr: String, line: String) -> String:
    if len(curr.bytes()) > len(line.bytes()):
        return ""
    if check(curr, line):
        return curr
    var least_instruction = ""
    for i in range(len(set)):
        var c = set[i]
        curr.append(Codepoint.ord(c))
        var perm = search_inner(set, curr, line)
        if perm != "":
            if least_instruction == "":
                least_instruction = perm
            if len(perm.bytes()) < len(least_instruction.bytes()):
                least_instruction = perm
        var new_curr = String(curr.removesuffix(c))
        curr = new_curr
    return least_instruction


def search(characters: List[String], line: String) -> String:
    var curr: String = ""
    if len(characters) == 0:
        return "r"
    if len(characters) == len(line.bytes()):
        for i in range(len(characters)):
            var s = "".join(characters[:i])
            var multiple = line.byte_length() / s.byte_length() + 1
            var new_s = s * multiple
            if line in new_s:
                return s
    return search_inner(characters, curr, line)


def main() raises:
    var fh = open("./day4.input", mode="r")
    var lines = fh.read().strip().split("\n")
    var min_total_instruction = 0
    for line in lines:
        var characters: List[String] = []
        for c in line.bytes():
            if c != UInt8(ord("?")):
                characters.append(chr(Int(c)))
        var instruction = search(characters, String(line))
        min_total_instruction += instruction.byte_length()
    print(min_total_instruction)
    var complete_barcode = "".join(lines)
    complete_barcode += "?" * complete_barcode.byte_length()
    var actual_length = complete_barcode.byte_length() / 2
    for window in range(1, actual_length):
        var window_values = String()
        for b in complete_barcode.as_bytes()[:window]:
            window_values.append(Codepoint(b))
        var doesnt_work = False
        var window_values_bytes = window_values.as_bytes()
        var complete_barcode_bytes = complete_barcode.as_bytes()
        for check_idx in range(window, complete_barcode.byte_length()):
            var window_idx = check_idx % window
            if window_values_bytes[window_idx] == UInt8(ord("?")):
                window_values_bytes[window_idx] = complete_barcode_bytes[
                    check_idx
                ]
            elif window_values_bytes[window_idx] != complete_barcode_bytes[
                check_idx
            ] and complete_barcode_bytes[check_idx] != UInt8(ord("?")):
                doesnt_work = True
                break
        if not doesnt_work:
            print(window)
            break
