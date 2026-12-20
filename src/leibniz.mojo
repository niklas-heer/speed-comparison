from std.io.file import open
from std.ffi import external_call


def main() raises:
    var file = open("rounds.txt", "r")
    var rounds = UInt32(Int(file.read().strip()))
    var result = Float64(0)
    var i = UInt32(0)
    while i < rounds:
        var sign = 1.0 - 2.0 * Float64(i & 1)
        result += sign / Float64(2 * i + 1)
        i += 1
    var fmt = String("%.16f\n")
    _ = external_call["printf", Int32, num_fixed_args=1](
        fmt.as_c_string_slice().unsafe_ptr(), result * 4
    )
