@file:OptIn(kotlinx.cinterop.ExperimentalForeignApi::class)

import kotlinx.cinterop.*
import platform.posix.*

private fun readRounds(): Int = memScoped {
    val file = fopen("rounds.txt", "r") ?: error("Cannot open rounds.txt")
    val buffer = allocArray<ByteVar>(64)
    try {
        fgets(buffer, 64, file) ?: error("Cannot read rounds.txt")
        buffer.toKString().trim().toInt()
    } finally {
        fclose(file)
    }
}

fun computePi(rounds: Int): Double {
    val end = rounds + 2
    var pi = 1.0
    var i = 2
    while (i < end) {
        val x = -1.0 + 2.0 * (i and 1)
        pi += x / (2 * i - 1)
        i += 1
    }
    return pi * 4.0
}

fun main() {
    val rounds = readRounds()
    printf("%.16f\n", computePi(rounds))
}
