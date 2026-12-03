public class FinderC {
    public static void main(String[] args) {
        int[] numbers = {4, 6, 7, 3};
        int primeNumber = -1;

        for (int number : numbers) {
            if (isPrime(number)) {
                primeNumber = number;
                            break;
                        }
                        }

        System.out.println(primeNumber != -1 ? "Result: " + primeNumber : "No result found.");
                    }

    private static boolean isPrime(int number) {
        if (number <= 1) {
            return false;
                }
        for (int i = 2; i * i <= number; i++) {
            if (number % i == 0) {
                return false;
            }
        }
        return true;
    }
}
