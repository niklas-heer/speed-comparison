let rounds = UInt64(readLine()!)!

let signs = SIMD8<Double>(-1.0, 1.0, -1.0, 1.0, -1.0, 1.0, -1.0, 1.0)
var den = SIMD8<Double>(3.0, 5.0, 7.0, 9.0, 11.0, 13.0, 15.0, 17.0)
let step = SIMD8<Double>(repeating: 16.0)
var acc = SIMD8<Double>.zero

var chunks = rounds / 8
while chunks > 0 {
    acc += signs / den
    den += step
    chunks &-= 1
}

var pi = 1.0 + acc.sum()
let vecTerms = rounds &- (rounds % 8)
var i = vecTerms &+ 2
let end = rounds &+ 2
while i < end {
    let x = -1.0 + 2.0 * Double(i & 1)
    pi += x / Double(i &* 2 &- 1)
    i &+= 1
}

pi *= 4.0
print(pi)
