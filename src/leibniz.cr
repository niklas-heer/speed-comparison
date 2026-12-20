rounds = File.read("rounds.txt").strip.to_u32
stop = rounds &+ 3_u32

pi = 1.0_f64
i = 2_u32

while i < stop
  x = -1.0_f64 + 2.0_f64 * (i & 1_u32).to_f64
  pi += x / (i &* 2_u32 &- 1_u32).to_f64
  i &+= 1_u32
end

pi *= 4.0_f64
printf("%.16f\n", pi)
