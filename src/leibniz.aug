module Leibniz

fn parse_int(s: Str) -> Int effect[Pure]
  let mut acc: Int = 0
  let mut i: Int = 0
  let n: Int = len(s)
  while i < n
    let b: Int = str_byte(s, i)
    if b >= 48 && b <= 57
      acc = acc * 10 + (b - 48)
    end
    i = i + 1
  end
  return acc
end

fn digit_char(d: Int) -> Str effect[Pure]
  if d == 0
    return "0"
  end
  if d == 1
    return "1"
  end
  if d == 2
    return "2"
  end
  if d == 3
    return "3"
  end
  if d == 4
    return "4"
  end
  if d == 5
    return "5"
  end
  if d == 6
    return "6"
  end
  if d == 7
    return "7"
  end
  if d == 8
    return "8"
  end
  return "9"
end

fn int_to_dec(v: Int) -> Str effect[Pure]
  if v == 0
    return "0"
  end
  let mut n: Int = v
  let mut out: Str = ""
  while n > 0
    out = str_concat(digit_char(n % 10), out)
    n = n / 10
  end
  return out
end

fn fmt_fixed16(x: Float) -> Str effect[Pure]
  let mut v: Float = x
  let mut prefix: Str = ""
  if v < 0.0
    prefix = "-"
    v = 0.0 - v
  end
  let mut whole: Int = float_to_int(v)
  let scale: Int = 10000000000000000
  let mut frac_i: Int = float_to_int((v - int_to_float(whole)) * 10000000000000000.0 + 0.5)
  if frac_i >= scale
    whole = whole + 1
    frac_i = frac_i - scale
  end
  let mut frac_s: Str = ""
  let mut tmp: Int = frac_i
  let mut i: Int = 0
  while i < 16
    frac_s = str_concat(digit_char(tmp % 10), frac_s)
    tmp = tmp / 10
    i = i + 1
  end
  return str_concat(prefix, str_concat(int_to_dec(whole), str_concat(".", frac_s)))
end

fn main() -> Int effect[Io]
  let rounds: Int = parse_int(read_text("rounds.txt"))
  let mut pi: Float = 1.0
  let mut sign: Float = -1.0
  let mut denom: Float = 3.0
  let limit: Int = rounds + 2
  let mut i: Int = 2
  while i < limit
    pi = pi + (sign / denom)
    sign = 0.0 - sign
    denom = denom + 2.0
    i = i + 1
  end
  pi = pi * 4.0
  write_text("/dev/stdout", str_concat(fmt_fixed16(pi), "\n"))
  return exit_code(0)
end
