def main():
    with open("rounds.txt") as file:
        rounds = int(file.read())

    # Match the baseline's rounds + 1 terms after the initial 1.
    pairs, tail = divmod(rounds + 1, 2)
    total = -1.0 / (4 * pairs + 3) if tail else 0.0

    # Sum small contributions first. Each pair is -1/d + 1/(d+2).
    for d in range(4 * pairs - 1, 2, -4):
        total -= 2.0 / (d * (d + 2))

    print(f"{4.0 * (1.0 + total):.16f}")


if __name__ == "__main__":
    main()
