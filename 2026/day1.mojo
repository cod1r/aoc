def main():
    try:
        var inp = open("./day1.input", "r")
        var lines = inp.read().strip().split("\n")
        var nums_count = Dict[Int, Int]()
        for line in lines:
            var num = Int(line)
            if nums_count.find(num) == None:
                nums_count[num] = 1
            else:
                nums_count[num] += 1
        var items = List[Tuple[Int, Int]]()
        for item in nums_count.items():
            items.append((item.key, item.value))
        var span = Span[Tuple[Int, Int]](items)
        sort(
            span,
            lambda (t1: Tuple[Int, Int], t2: Tuple[Int, Int]) -> Bool: t1[1]
            < t2[1],
        )
        var top_three = span[len(span) - 1 - 2 :]
        print(top_three[0][0] * top_three[1][0] * top_three[2][0])
        var bottom_three = span[:3]
        print(bottom_three[0][0] * bottom_three[1][0] * bottom_three[2][0])
    except e:
        print(e)
