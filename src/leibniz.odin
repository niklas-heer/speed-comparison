package main

import "core:fmt"
import "core:os"

parse_u32 :: proc(buf: []u8) -> u32 {
    n: u32 = 0
    for b in buf {
        if b < '0' || b > '9' {
            break
        }
        n = n * 10 + u32(b - '0')
    }
    return n
}

main :: proc() {
    data, err := os.read_entire_file("rounds.txt", context.allocator)
    if err != nil {
        fmt.eprintln("Failed to read rounds.txt")
        return
    }

    rounds := parse_u32(data)
    end := rounds + 2

    pi: f64 = 1.0
    for i: u32 = 2; i < end; i += 1 {
        x := -1.0 + 2.0 * f64(i & 1)
        pi += x / f64(2 * i - 1)
    }

    pi *= 4.0

    buf: [64]u8
    s := fmt.bprintf(buf[:], "%.16f\n", pi)
    os.write(os.stdout, buf[:len(s)])
}
