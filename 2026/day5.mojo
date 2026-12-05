from std.collections import Set


struct Button(Copyable, Writable):
    var op: String
    var operand: List[Int]

    def __init__(out self, op: String, operand: List[Int]):
        self.op = op
        self.operand = operand.copy()

    def __init__(out self, *, copy: Self):
        self.op = copy.op
        self.operand = copy.operand.copy()
    
    def __eq__(self, other: Self) -> Bool:
        return self.op == other.op and self.operand == other.operand


def parse_button(str_button: String) raises -> Button:
    if "*" in str_button or "/" in str_button:
        var op = chr(Int(str_button.as_bytes()[1]))
        var num = chr(Int(str_button.as_bytes()[2]))
        var list: List = [Int(num)]
        return Button(op, list.copy())
    elif "->" in str_button:
        var split = str_button.split("->")
        var nums: List[Int] = [
            Int(chr(Int(split[0].as_bytes()[1]))),
            Int(chr(Int(split[1].as_bytes()[0]))),
        ]
        return Button("->", nums.copy())
    elif "oct" in str_button:
        return Button("oct", [])
    elif "bksp" in str_button:
        return Button("bksp", [])
    var nums: List = [Int(chr(Int(str_button.as_bytes()[1])))]
    return Button("", nums.copy())


def apply_button(val: String, button: Button) raises -> String:
    var list = button.operand.copy()
    match button.op:
        case "*":
            return String(Int(val) * list[0])
        case "/":
            return String(Int(val) // list[0])
        case "->":
            var new_val = String()
            for b in val.as_bytes():
                if chr(Int(b)) == String(list[0]):
                    new_val.append(Codepoint.ord(String(list[1])))
                else:
                    new_val.append(Codepoint(b))
            return new_val
        case "oct":
            return String(unsafe_from_utf8=oct(Int(val)).as_bytes()[2:])
        case "bksp":
            if val == "0":
                return val
            if val.byte_length() == 1:
                return "0"
            return String(
                unsafe_from_utf8=val.as_bytes()[: val.byte_length() - 1]
            )
    if val == "0":
        return String(list[0])
    return val + String(list[0])


def try_all_button_presses(
    buttons: List[Button], mut curr: List[Button], val: String
) raises -> Set[Int]:
    if len(curr) == 3:
        return {Int(val)}
    var acc = Set[Int]()
    for button in buttons:
        curr.append(button.copy())
        var applied = apply_button(val, button)
        acc.add(Int(applied))
        var new_set = try_all_button_presses(buttons, curr, applied)
        var _ = curr.pop()
        acc = acc.union(new_set)
    return acc.copy()


def main() raises:
    var fh = open("./day5.input", mode="r")
    var input = fh.read().strip()
    var str_buttons = input.split(" ")
    var buttons: List[Button] = []
    for s in str_buttons:
        var button = parse_button(String(s))
        buttons.append(button.copy())
    var curr: List[Button] = []
    var set = try_all_button_presses(buttons, curr, "0")
    var sum = 0
    for n in set:
        sum += n
    print(sum)
    var lst: List[String] = ["0"]
    var nums = Set[Int]()
    while len(lst) > 0:
        var val = lst.pop()
        for button in buttons:
            var applied = apply_button(val, button)
            if applied.byte_length() > 4 or Int(applied) in nums:
                continue
            lst.append(applied)
            nums.add(Int(applied))
    var sum2 = 0
    for n in nums:
        sum2 += n
    print(sum2)