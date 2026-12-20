import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Locale;

public class leibniz {
    private static double computePi(int rounds) {
        double sum = 0.0;
        double sign = 1.0;
        double d = 1.0;
        for (int i = 0; i < rounds; i++) {
            sum += sign / d;
            sign = -sign;
            d += 2.0;
        }
        return sum * 4.0;
    }

    public static void main(String[] args) throws IOException {
        int rounds = Integer.parseInt(Files.readString(Path.of("rounds.txt")).trim());
        System.out.printf(Locale.ROOT, "%.16f%n", computePi(rounds));
    }
}
