from std.io.file import open


def main() raises:
    var file = open("rounds.txt", "r")
    var rounds = UInt32(Int(file.read().strip()))
    var result = Float64(0)
    var i = UInt32(0)
    while i < rounds:
        var sign = 1.0 - 2.0 * Float64(i & 1)
        result += sign / Float64(2 * i + 1)
        i += 1
    print(result * 4)
