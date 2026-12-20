let rounds = UInt64(readLine()!)! &+ 2
let pairEnd = rounds &- 1
var pi = 1.0

var i: UInt64 = 2
// Sum pairs while both terms are in range, then the final odd term if any.
while i < pairEnd {
    pi = relaxed_add(pi, -1.0 / Double(i &* 2 &- 1))
    pi = relaxed_add(pi, 1.0 / Double(i &* 2 &+ 1))
    i &+= 2
}
if i < rounds {
    pi = relaxed_add(pi, -1.0 / Double(i &* 2 &- 1))
}

pi *= 4.0
print(pi)
