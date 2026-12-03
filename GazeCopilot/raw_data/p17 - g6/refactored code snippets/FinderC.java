public class FinderC {
    public static void main(String[] args) {
        int[] numbers = {4, 6, 7, 3};
        int primeNumber = findFirstPrime(numbers);

        if (primeNumber != -1) {
            System.out.println("Result: " + primeNumber);
        }   else {
             System.out.println("No result found.");
        }
    }

    private static int findFirstPrime(int[] numbers) {
        int primeCandidate = -1;
        int index = 0;

        while (index < numbers.length) {
            int currentNumber = numbers[index];
            if (isPrime(currentNumber)) {
                primeCandidate = currentNumber;
                break;
            }
            index++;
        }

        return primeCandidate;
    }

    private static boolean isPrime(int number) {
        if (number <= 1) {
            return false;
        }

        for (int divisor = 2; divisor * divisor <= number; divisor++) {
            if (number % divisor == 0) {
                return false;
            }
        }

        return true;
    }
}
