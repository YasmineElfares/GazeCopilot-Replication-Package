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

        if (primeNumber != -1) {
            System.out.println("Result: " + primeNumber);
        }   else {
             System.out.println("No result found.");
        }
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
