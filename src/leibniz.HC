// HolyC (hcc). Leibniz series in F64, terms k = 0 .. rounds
// (rounds + 1 terms), as in Rust and C.

I64 Main()
{
  I64 size, rounds, i;
  U8 *text = FileRead("rounds.txt", &size);
  if (!text) {
    "Cannot read rounds.txt\n";
    return 1;
  }
  rounds = strtoll(text, NULL, 10);
  Free(text);

  F64 pi = 1.0, sign = -1.0, d = 1.0;
  for (i = 1; i <= rounds; i++) {
    d += 2.0;
    pi += sign / d;
    sign = -sign;
  }
  pi *= 4.0;
  // tos.HH declares libc's printf, which prints correctly rounded decimals.
  printf("%.16f\n", pi);
  return 0;
}
