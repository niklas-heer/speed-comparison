rounds <- scan("rounds.txt", what = integer(), quiet = TRUE)

# Signed denominators -(2n-1) or -(2n-3), ..., -3, 1, 5, ...: n terms, step 4.
# Reuse one small offset vector so each chunk allocates little memory.
chunk <- 65536
offsets <- seq(0, by = 4, length.out = chunk)
first <- -2 * rounds + 1 + (rounds %% 2) * 2

total <- 0
done <- 0
while (done < rounds) {
  size <- min(chunk, rounds - done)
  base <- first + 4 * done
  if (size == chunk) {
    total <- total + sum(4 / (offsets + base))
  } else {
    total <- total + sum(4 / (offsets[seq_len(size)] + base))
  }
  done <- done + size
}
pi <- total

cat(sprintf("%.16f\n", pi))
