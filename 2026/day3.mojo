def main() raises:
    var fh = open("./day3.input", mode="r")
    var input = fh.read().strip().split("\n")
    var squares = 0
    for i in range(len(input)):
        for k in range(len(input[i].as_bytes())):
            for j in range(
                1, min(len(input) - i, len(input[i].as_bytes()) - k)
            ):
                if (
                    input[i + j][byte=k + j] == "#"
                    and input[i + j][byte=k] == "#"
                    and input[i][byte=k + j] == "#"
                    and input[i][byte=k] == "#"
                ):
                    squares += 1
    print(squares)
    var trees: List[Tuple[Int, Int]] = []
    for i in range(len(input)):
        for j in range(len(input[i].as_bytes())):
            if input[i][byte=j] == "#":
                trees.append((i, j))
    var squares2 = 0
    for i, j in trees:
        for i2, j2 in trees:
            var diff_row = i2 - i
            var diff_col = j2 - j
            if j2 >= j and i2 <= i and i != i2 and j != j2:
                var i3 = i2 + diff_col
                var j3 = j2 + -diff_row
                var i4 = i3 + -diff_row
                var j4 = j3 + -diff_col
                if (i3, j3) in trees and (i4, j4) in trees:
                    squares2 += 1
    print(squares2 + squares)
