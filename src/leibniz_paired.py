def main():
    with open("rounds.txt") as file:
        rounds = int(file.read())

    # Match the baseline's rounds + 1 terms after the initial 1.
    pairs, tail = divmod(rounds + 1, 2)
    total = -1.0 / (4 * pairs + 3) if tail else 0.0

    # Sum small contributions first. Each pair is -1/d + 1/(d+2).
    # Float operands keep d * (d + 2) out of arbitrary-precision integers; both
    # are exact below 2**53, so the product rounds exactly as before.
    d = 4.0 * pairs - 1.0
    for _ in range(pairs):
        total -= 2.0 / (d * (d + 2.0))
        d -= 4.0

    print(f"{4.0 * (1.0 + total):.16f}")


if __name__ == "__main__":
    main()
